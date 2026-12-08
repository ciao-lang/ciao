:- module('http_messages.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for HTTP messages").

:- doc(module, "Messages are bytes; their header is text in UTF-8, and
   their content bytes.").

:- use_module(library(http/http_messages), [http_request_str/4, http_response_str/3]).
:- use_module(engine(io_basic), [string_bytes/2]).
:- use_module(library(lists), [append/3, member/2]).

% ---------------------------------------------------------------------------
:- doc(section, "Parsing").

:- test parse_request(U, A) => (U = "/caf\x00E9\", A = 'José')
   + not_fails
   # "The request URI and the header values are decoded from UTF-8.".

parse_request(URI, Agent) :-
    string_bytes("GET /caf\x00E9\ HTTP/1.0\r\nUser-Agent: Jos\x00E9\\r\n\r\n", Bytes),
    http_request_str(URI, Request, Bytes, []),
    member(user_agent(Agent), Request).

:- test parse_request_latin1(A) => (A = 'Jos\xDCE9\')
   + not_fails
   # "A header byte that is not valid UTF-8 (Latin-1 text) is the code
     0xDC00 plus the byte.".

parse_request_latin1(Agent) :-
    string_bytes("GET / HTTP/1.0\r\nUser-Agent: Jos", Bs0),
    append(Bs0, [0xE9|"\r\n\r\n"], Bytes),
    http_request_str(_, Request, Bytes, []),
    member(user_agent(Agent), Request).

:- test parse_response(L, C) => (L = 'http://h/\x00E9\', C = [0xC3,0xA9,0xFF])
   + not_fails
   # "The header of a response is decoded, its content is bytes as
     they are.".

parse_response(Location, Content) :-
    string_bytes("HTTP/1.0 302 Found\r\nLocation: http://h/\x00E9\\r\n\r\n", H),
    append(H, [0xC3,0xA9,0xFF], Bytes),
    http_response_str(Response, Bytes, []),
    member(location(Location), Response),
    member(content(Content), Response).

% ---------------------------------------------------------------------------
:- doc(section, "Printing").

:- test print_response(T) => (T = "HTTP/1.0 302 Found\r\nLocation: http://h/\x00E9\\r\n\r\n")
   + not_fails
   # "The header of a response is encoded in UTF-8, and the content is
     appended as it is.".

print_response(Text) :-
    http_response_str([status(redirection,302,"Found"), location('http://h/\x00E9\'), content([0xFF])], Bytes, []),
    append(H, [0xFF], Bytes),
    string_bytes(Text, H).

:- test print_request(T) => (T = "GET /caf\x00E9\ HTTP/1.0\r\n\r\n")
   + not_fails
   # "The request line is encoded in UTF-8, and the tail (the content)
     appended as it is.".

print_request(Text) :-
    http_request_str("/caf\x00E9\", [method(get)], Bytes, [0xFF]),
    append(H, [0xFF], Bytes),
    string_bytes(Text, H).
