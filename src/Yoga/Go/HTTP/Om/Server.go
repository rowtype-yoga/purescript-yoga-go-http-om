package ffi

import (
	"context"
	"io"
	"net"
	"net/http"
	"net/url"
	"slices"
	"sort"
	"strconv"
	"strings"
	"sync"
	"sync/atomic"
	"time"
	"unsafe"

	"github.com/i-am-the-slime/iris-go/eventloop"
	"github.com/i-am-the-slime/iris-go/exception"
)

// Server is the route table and, once listening, the Go http.Server.
type Server = *server

// RequestHandle is one request a route matched, with its response writer.
type RequestHandle = *handle

type BoundAddress struct {
	Address string
	Port    int
}

type server struct {
	routes         atomic.Pointer[[]route]
	adding         sync.Mutex
	maxBodyBytes   int64
	headersTimeout time.Duration
	requestTimeout time.Duration
	keepAlive      time.Duration
	http           *http.Server
	retire         func()
	stopped        sync.Once
	freshLock      sync.Mutex
	fresh          map[net.Conn]struct{}
	closing        bool
	around         atomic.Pointer[func(*handle) func(func())]
}

type route struct {
	method    string
	pattern   string
	bodyKind  string
	segments  []segment
	captures  []string
	literals  int
	signature string
	handler   func(*handle) func(func())
}

type segment struct {
	literal string
	capture string
}

// handle holds what every route needs and reads the rest of the request (query, headers,
// cookies) only when the route asks, so a request costs what its route reads.
type handle struct {
	writer        http.ResponseWriter
	request       *http.Request
	route         *route
	pathValues    []string
	pathStore     [2]string
	body          string
	form          *repeated
	query         *repeated
	headers       *pairs
	cookies       *pairs
	lock          sync.Mutex // guards query, headers, cookies, finished and wake
	wake          chan struct{}
	sent          atomic.Bool
	status        int // written by whoever wins sent, read once the handler finished
	finished      bool
	refusal       string // the message of a refusal, when refusalStatus is set
	refusalStatus int
}

// repeated is a query or form: sorted names, each with all its values.
type repeated struct {
	names  []string
	values [][]string
}

// pairs is headers or cookies: names, each with one value.
type pairs struct {
	names  []string
	values []string
}

// Path segments up to this many are split on the stack.
const stackSegments = 8

func CreateServerImpl(maxBodyBytes int, headersMilliseconds, requestMilliseconds, keepAliveMilliseconds float64) *server {
	return &server{
		maxBodyBytes:   int64(maxBodyBytes),
		headersTimeout: milliseconds(headersMilliseconds),
		requestTimeout: milliseconds(requestMilliseconds),
		keepAlive:      milliseconds(keepAliveMilliseconds),
	}
}

func AddRouteImpl(method string, pattern string, bodyKind string, handler func(*handle) func(func()), s *server) {
	segments := compile(pattern)
	added := route{method: strings.ToUpper(method), pattern: pattern, bodyKind: bodyKind, segments: segments, handler: handler}
	for _, part := range segments {
		if part.capture == "" {
			added.literals++
		} else {
			added.captures = append(added.captures, part.capture)
		}
	}
	added.signature = signature(segments)
	s.adding.Lock()
	defer s.adding.Unlock()
	routes := s.table()
	for _, existing := range routes {
		if existing.method == added.method && existing.signature == added.signature {
			panic(exception.NewError("Duplicate route shape: " + added.method + " " + pattern))
		}
	}
	routes = append(slices.Clip(routes), added)
	s.routes.Store(&routes)
}

// ListenImpl binds the address and serves in the background. The server keeps the program alive
// until CloseImpl.
func ListenImpl[R any](failed func(string) R, bound func(BoundAddress) R, host string, port int, s *server) R {
	listener, err := net.Listen("tcp", net.JoinHostPort(host, strconv.Itoa(port)))
	if err != nil {
		return failed(err.Error())
	}
	s.http = &http.Server{
		Handler:           s,
		ReadHeaderTimeout: s.headersTimeout,
		ReadTimeout:       s.requestTimeout,
		IdleTimeout:       s.keepAlive,
		ConnState:         s.track,
	}
	s.retire = eventloop.Hold()
	go s.http.Serve(listener)
	address := listener.Addr().(*net.TCPAddr)
	return bound(BoundAddress{Address: address.IP.String(), Port: address.Port})
}

// CloseImpl stops accepting connections, closes the ones that never sent a request, waits for the
// requests in flight, and then resumes the fiber.
func CloseImpl(s *server, finished func()) {
	retire := eventloop.Hold()
	go func() {
		if s.http != nil {
			s.closeFresh()
			s.http.Shutdown(context.Background())
		}
		finished()
		s.stopped.Do(func() {
			if s.retire != nil {
				s.retire()
			}
		})
		retire()
	}()
}

// track remembers connections that have not sent a request yet. http.Server.Shutdown only treats
// those as idle once they are five seconds old, so a client that dialed a spare connection would
// hold up closing.
func (s *server) track(connection net.Conn, state http.ConnState) {
	s.freshLock.Lock()
	defer s.freshLock.Unlock()
	if state != http.StateNew {
		delete(s.fresh, connection)
		return
	}
	if s.closing {
		connection.Close()
		return
	}
	if s.fresh == nil {
		s.fresh = map[net.Conn]struct{}{}
	}
	s.fresh[connection] = struct{}{}
}

func (s *server) closeFresh() {
	s.freshLock.Lock()
	defer s.freshLock.Unlock()
	s.closing = true
	for connection := range s.fresh {
		connection.Close()
	}
	s.fresh = nil
}

func PathNamesImpl(h *handle) []string {
	if h.route == nil {
		return nil
	}
	return h.route.captures
}
func PathValuesImpl(h *handle) []string    { return h.pathValues }
func QueryNamesImpl(h *handle) []string    { return h.queryParts().names }
func QueryValuesImpl(h *handle) [][]string { return h.queryParts().values }
func HeaderNamesImpl(h *handle) []string   { return h.headerParts().names }
func HeaderValuesImpl(h *handle) []string  { return h.headerParts().values }
func CookieNamesImpl(h *handle) []string   { return h.cookieParts().names }
func CookieValuesImpl(h *handle) []string  { return h.cookieParts().values }
func FormNamesImpl(h *handle) []string     { return h.formParts().names }
func FormValuesImpl(h *handle) [][]string  { return h.formParts().values }
func BodyKindImpl(h *handle) string {
	if h.route == nil {
		return "none"
	}
	return h.route.bodyKind
}
func BodyImpl(h *handle) string      { return h.body }
func BodyPresentImpl(h *handle) bool { return h.body != "" }

// queryParts, headerParts and cookieParts read their part of the request the first time a route
// asks for it.
func (h *handle) queryParts() *repeated {
	h.lock.Lock()
	defer h.lock.Unlock()
	if h.query == nil {
		names, values := sortedValues(h.request.URL.Query())
		h.query = &repeated{names: names, values: values}
	}
	return h.query
}

func (h *handle) headerParts() *pairs {
	h.lock.Lock()
	defer h.lock.Unlock()
	if h.headers == nil {
		names, values := headers(h.request)
		h.headers = &pairs{names: names, values: values}
	}
	return h.headers
}

func (h *handle) cookieParts() *pairs {
	h.lock.Lock()
	defer h.lock.Unlock()
	if h.cookies == nil {
		names, values := cookies(h.request.Header.Get("Cookie"))
		h.cookies = &pairs{names: names, values: values}
	}
	return h.cookies
}

func (h *handle) formParts() *repeated {
	if h.form == nil {
		return &noFields
	}
	return h.form
}

var noFields repeated

// finish is how the handler says it is done. One that finishes before it returns, as an IO
// handler does, never makes the request wait on a channel.
func (h *handle) finish() {
	h.lock.Lock()
	defer h.lock.Unlock()
	h.finished = true
	if h.wake != nil {
		close(h.wake)
	}
}

func (h *handle) awaitFinish() {
	h.lock.Lock()
	if h.finished {
		h.lock.Unlock()
		return
	}
	h.wake = make(chan struct{})
	wake := h.wake
	h.lock.Unlock()
	<-wake
}

// SendResponseImpl writes the status, headers and body. A body is written only when hasBody and
// the status allows one; defaultType is the content type when the headers name none.
func SendResponseImpl(status int, names []string, values []string, hasBody bool, body string, defaultType string, h *handle) {
	if !h.sent.CompareAndSwap(false, true) {
		return
	}
	h.status = status
	header := h.writer.Header()
	typed := false
	for index, name := range names {
		header.Set(name, values[index])
		if strings.EqualFold(name, "content-type") {
			typed = true
		}
	}
	forbidsBody := status < 200 || status == 204 || status == 304
	if forbidsBody || !hasBody {
		h.writer.WriteHeader(status)
		return
	}
	if !typed {
		header.Set("Content-Type", defaultType)
	}
	h.writer.WriteHeader(status)
	io.WriteString(h.writer, body)
}

// SendFailureImpl answers 500 unless a response was already sent.
func SendFailureImpl(h *handle) {
	if h.sent.CompareAndSwap(false, true) {
		h.status = http.StatusInternalServerError
		plain(h.writer, http.StatusInternalServerError, "Internal Server Error")
	}
}

func (s *server) ServeHTTP(writer http.ResponseWriter, request *http.Request) {
	h := &handle{writer: writer, request: request}
	s.prepare(h)
	if around := s.around.Load(); around != nil {
		(*around)(h)(h.finish)
	} else {
		ServeRouteImpl(h, h.finish)
	}
	h.awaitFinish()
	if h.sent.CompareAndSwap(false, true) {
		plain(writer, http.StatusInternalServerError, "Internal Server Error")
	}
}

// prepare finds the request's route and reads its body, or notes how the server refuses it.
func (s *server) prepare(h *handle) {
	var segments [stackSegments]string
	path, err := decodePath(h.request.URL.EscapedPath(), segments[:0])
	if err != nil {
		h.refuse(http.StatusBadRequest, "Malformed percent-encoding in request path")
		return
	}
	routes := s.table()
	selected, known := selectRoute(routes, path, strings.ToUpper(h.request.Method))
	if selected == nil {
		if !known {
			h.refuse(http.StatusNotFound, "Not Found")
			return
		}
		h.writer.Header().Set("Allow", allowed(routes, path))
		h.refuse(http.StatusMethodNotAllowed, "Method Not Allowed")
		return
	}
	h.route = selected
	h.pathValues = captured(selected, path, h.pathStore[:0])
	if status, message := s.readBody(selected.bodyKind, h.request, h); status != 0 {
		h.refuse(status, message)
	}
}

func (h *handle) refuse(status int, message string) {
	h.refusalStatus = status
	h.refusal = message
}

// ServeRouteImpl runs the request's route, or answers with the server's refusal.
func ServeRouteImpl(h *handle, finished func()) {
	if h.refusalStatus == 0 {
		h.route.handler(h)(finished)
		return
	}
	if h.sent.CompareAndSwap(false, true) {
		h.status = h.refusalStatus
		plain(h.writer, h.refusalStatus, h.refusal)
	}
	finished()
}

// SetAroundImpl makes every request, the refused ones too, go through around.
func SetAroundImpl(around func(*handle) func(func()), s *server) {
	s.around.Store(&around)
}

func (s *server) table() []route {
	if routes := s.routes.Load(); routes != nil {
		return *routes
	}
	return nil
}

// readBody fills the handle's body for the route's body kind, or returns the status and message
// to refuse the request with.
func (s *server) readBody(kind string, request *http.Request, h *handle) (int, string) {
	if kind == "none" {
		return 0, ""
	}
	if request.ContentLength > s.maxBodyBytes {
		return http.StatusRequestEntityTooLarge, "Payload Too Large"
	}
	data, err := s.readAll(request)
	if err != nil {
		return http.StatusBadRequest, err.Error()
	}
	if int64(len(data)) > s.maxBodyBytes {
		return http.StatusRequestEntityTooLarge, "Payload Too Large"
	}
	if len(data) == 0 {
		return 0, ""
	}
	body := unsafe.String(unsafe.SliceData(data), len(data))
	mediaType, _, _ := strings.Cut(request.Header.Get("Content-Type"), ";")
	mediaType = strings.ToLower(strings.TrimSpace(mediaType))
	switch kind {
	case "text":
		if mediaType != "text/plain" {
			return http.StatusUnsupportedMediaType, "Expected text/plain request body"
		}
	case "json":
		if mediaType != "application/json" && !strings.HasSuffix(mediaType, "+json") {
			return http.StatusUnsupportedMediaType, "Expected application/json request body"
		}
	case "form":
		if mediaType != "application/x-www-form-urlencoded" {
			return http.StatusUnsupportedMediaType, "Expected application/x-www-form-urlencoded request body"
		}
		form, err := url.ParseQuery(body)
		if err != nil {
			return http.StatusBadRequest, err.Error()
		}
		names, values := sortedValues(form)
		h.form = &repeated{names: names, values: values}
	}
	h.body = body
	return 0, ""
}

// readAll reads the body, up to one byte past the limit. A body whose length the client sent
// (net/http reads no further than that) goes into a buffer of exactly that size; nothing writes
// to the buffer afterwards, so the body string shares it.
func (s *server) readAll(request *http.Request) ([]byte, error) {
	if request.ContentLength <= 0 {
		return io.ReadAll(io.LimitReader(request.Body, s.maxBodyBytes+1))
	}
	data := make([]byte, request.ContentLength)
	if _, err := io.ReadFull(request.Body, data); err != nil {
		return nil, err
	}
	return data, nil
}

// selectRoute finds, among the routes whose shape fits the path, the one for the method with the
// most literal segments, and says whether any route fits the path at all.
func selectRoute(routes []route, path []string, method string) (*route, bool) {
	var best *route
	known := false
	for index := range routes {
		candidate := &routes[index]
		if !candidate.fits(path) {
			continue
		}
		known = true
		if candidate.method == method && (best == nil || candidate.literals > best.literals) {
			best = candidate
		}
	}
	return best, known
}

func (r *route) fits(path []string) bool {
	if len(r.segments) != len(path) {
		return false
	}
	for index, part := range r.segments {
		if part.capture == "" && part.literal != path[index] {
			return false
		}
	}
	return true
}

// captured appends the path's values at the route's captures to store.
func captured(r *route, path []string, store []string) []string {
	if len(r.captures) == 0 {
		return nil
	}
	for index, part := range r.segments {
		if part.capture != "" {
			store = append(store, path[index])
		}
	}
	return store
}

func allowed(routes []route, path []string) string {
	var methods []string
	for index := range routes {
		candidate := &routes[index]
		if candidate.fits(path) && !slices.Contains(methods, candidate.method) {
			methods = append(methods, candidate.method)
		}
	}
	sort.Strings(methods)
	return strings.Join(methods, ", ")
}

func compile(pattern string) []segment {
	var segments []segment
	for _, part := range split(pattern) {
		if strings.HasPrefix(part, ":") {
			segments = append(segments, segment{capture: part[1:]})
		} else {
			segments = append(segments, segment{literal: part})
		}
	}
	return segments
}

func signature(segments []segment) string {
	parts := make([]string, len(segments))
	for index, part := range segments {
		if part.capture != "" {
			parts[index] = ":"
		} else {
			parts[index] = part.literal
		}
	}
	return strings.Join(parts, "/")
}

func split(path string) []string {
	if path == "/" || path == "" {
		return nil
	}
	return strings.Split(strings.TrimPrefix(path, "/"), "/")
}

// decodePath appends the path's decoded segments to parts, splitting it as split does.
func decodePath(escaped string, parts []string) ([]string, error) {
	if escaped == "/" || escaped == "" {
		return parts, nil
	}
	rest := strings.TrimPrefix(escaped, "/")
	for {
		part, after, more := strings.Cut(rest, "/")
		decoded, err := url.PathUnescape(part)
		if err != nil {
			return nil, err
		}
		parts = append(parts, decoded)
		if !more {
			return parts, nil
		}
		rest = after
	}
}

func sortedValues(values url.Values) ([]string, [][]string) {
	names := make([]string, 0, len(values))
	for name := range values {
		names = append(names, name)
	}
	sort.Strings(names)
	lists := make([][]string, len(names))
	for index, name := range names {
		lists[index] = values[name]
	}
	return names, lists
}

func headers(request *http.Request) ([]string, []string) {
	names := append(make([]string, 0, len(request.Header)+1), "host")
	values := append(make([]string, 0, len(request.Header)+1), request.Host)
	for name, list := range request.Header {
		names = append(names, strings.ToLower(name))
		values = append(values, strings.Join(list, ", "))
	}
	return names, values
}

func cookies(header string) ([]string, []string) {
	var names, values []string
	if header == "" {
		return names, values
	}
	for _, cookie := range strings.Split(header, ";") {
		separator := strings.Index(cookie, "=")
		if separator < 0 {
			continue
		}
		name := strings.TrimSpace(cookie[:separator])
		if name == "" {
			continue
		}
		encoded := strings.TrimSpace(cookie[separator+1:])
		value, err := url.PathUnescape(encoded)
		if err != nil {
			value = encoded
		}
		names = append(names, name)
		values = append(values, value)
	}
	return names, values
}

func plain(writer http.ResponseWriter, status int, message string) {
	writer.Header().Set("Content-Type", "text/plain; charset=utf-8")
	writer.WriteHeader(status)
	io.WriteString(writer, message)
}

func milliseconds(value float64) time.Duration {
	return time.Duration(value * float64(time.Millisecond))
}

func RequestMethodImpl(h *handle) string { return h.request.Method }

func RequestPathImpl(h *handle) string { return h.request.URL.Path }

func RequestHeaderImpl[R any](nothing R, just func(string) R, name string, h *handle) R {
	values := h.request.Header.Values(name)
	if len(values) == 0 {
		if strings.EqualFold(name, "host") {
			return just(h.request.Host)
		}
		return nothing
	}
	return just(strings.Join(values, ", "))
}

// SetResponseHeaderImpl adds a header the route's own headers may still replace.
func SetResponseHeaderImpl(name string, value string, h *handle) {
	h.writer.Header().Set(name, value)
}

func ResponseStatusImpl(h *handle) int { return h.status }
