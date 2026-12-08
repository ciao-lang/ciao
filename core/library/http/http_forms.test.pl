:- module('http_forms.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for HTTP forms").

:- doc(module, "Form values are characters: percent-encoding is of the
   bytes of their UTF-8, and the content of a request is bytes.").

:- use_module(library(http/http_forms), [form_encode_value/3, form_decode_value/3, http_parse_form/2]).
form_encode_value(V, E, T) :- http_forms:form_encode_value(V, E, T).
form_decode_value(E, V, T) :- http_forms:form_decode_value(E, V, T).
http_parse_form(R, D) :- http_forms:http_parse_form(R, D).
:- use_module(engine(io_basic), [string_bytes/2]).
:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------
:- doc(section, "Encoding and decoding values").

:- test form_encode_value(V, E, T) : (V = "Jos\x00E9\ \x20AC\", T = [])
   => (E = "Jos%C3%A9+%E2%82%AC") + not_fails
   # "The bytes of the UTF-8 of a value are percent-encoded.".

:- test form_decode_value(E, V, T) : (E = "Jos%C3%A9+%E2%82%AC", T = [])
   => (V = "Jos\x00E9\ \x20AC\") + not_fails
   # "Escaped bytes are decoded from UTF-8.".

:- test form_decode_value(E, V, T) : (E = "Jos\x00E9\+%E2%82%AC", T = [])
   => (V = "Jos\x00E9\ \x20AC\") + not_fails
   # "A character that is not escaped is kept.".

:- test form_decode_value(E, V, T) : (E = "100%", T = [])
   => (V = "100%") + not_fails
   # "A % not followed by two hexadecimal digits is kept.".

:- test form_decode_value(E, V, T) : (E = "a%E9", T = [])
   => (V = "a\xDCE9\") + not_fails
   # "An escaped byte that is not valid UTF-8 is the code 0xDC00 plus
     the byte.".

% ---------------------------------------------------------------------------
:- doc(section, "Parsing forms").

:- test http_parse_form(R, D) : (R = [method(get), uri("/p?n=Jos%C3%A9&m=a+b")])
   => (D = [n='Jos\x00E9\', m='a b']) + not_fails
   # "The values of a query are decoded.".

:- test parse_post(D) => (D = [n='Jos\x00E9\'])
   + not_fails
   # "A form in the content of a request (bytes, here a character that
     is not escaped) is decoded.".

parse_post(Dic) :-
    string_bytes("n=Jos\x00E9\", Bytes),
    http_forms:http_parse_form([method(post),
                     content_type(application, 'x-www-form-urlencoded', []),
                     content(Bytes)], Dic).

:- test parse_multipart(D) => (D = ['caf\x00E9\'='Jos\x00E9\', f=file('n\x00E9\.bin', [0xFF,0xC3,10|_])])
   + not_fails
   # "Multipart form data: the names, file names and values of fields
     are decoded, the contents of files are bytes (as they are; the
     CRLF before the boundary is still in them).".

parse_multipart(Dic) :-
    string_bytes("--B\r\nContent-Disposition: form-data; name=\"caf\x00E9\\"\r\n\r\nJos\x00E9\\r\n--B\r\nContent-Disposition: form-data; name=\"f\"; filename=\"n\x00E9\.bin\"\r\n\r\n", H),
    string_bytes("\r\n--B--\r\n", T),
    append(H, [0xFF,0xC3,10|T], Bytes),
    http_forms:http_parse_form([method(post),
                     content_type(multipart, 'form-data', [boundary="B"]),
                     content(Bytes)], Dic).
