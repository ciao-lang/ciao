:- module('openpg.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for openpg").

:- use_module(library(openpg), [pg_code_url/4]).
pg_code_url(PGLoc, Code, Ext, URL) :- openpg:pg_code_url(PGLoc, Code, Ext, URL).

:- test pg_code_url(L, C, E, U)
   : (L = ciaolang, C = "p(X) :- q([X|_]), !.\n", E = '.pl')
   => (U = "https://ciao-lang.org/playground/?code=p%28X%29%20%3A-%20q%28%5BX%7C_%5D%29%2C%20%21.%0A&ext=.pl")
   + not_fails
   # "Reserved characters, parentheses included, are percent-encoded.".

:- test pg_code_url(L, C, E, U)
   : (L = ciaolang, C = "% ?- p(\"a b\", 'c', #{}).\n", E = '.pl')
   => (U = "https://ciao-lang.org/playground/?code=%25%20%3F-%20p%28%22a%20b%22%2C%20%27c%27%2C%20%23%7B%7D%29.%0A&ext=.pl")
   + not_fails
   # "So are the characters that delimit URLs or their parts.".

:- test pg_code_url(L, C, E, U) : (L = ciaolang, C = "aZ09-._~", E = '.pl')
   => (U = "https://ciao-lang.org/playground/?code=aZ09-._~&ext=.pl")
   + not_fails
   # "Unreserved characters are left as they are.".

:- test pg_code_url(L, C, E, U) : (L = ciaolang, C = "á€", E = '.pl')
   => (U = "https://ciao-lang.org/playground/?code=%C3%A1%E2%82%AC&ext=.pl")
   + not_fails
   # "Text read from a source file is UTF-8, and each byte is encoded.".

:- test pg_code_url(L, C, E, U) : (L = ciaolang, C = [8364], E = '.pl')
   => (U = "https://ciao-lang.org/playground/?code=%E2%82%AC&ext=.pl")
   + not_fails
   # "A code above 255 is encoded as the UTF-8 of that code point.".

:- test pg_code_url(L, C, E, U) : (L = local, C = "", E = '.md')
   => (U = "http://localhost:8001/playground/?code=&ext=.md")
   + not_fails
   # "The location and the extension are those given.".

:- test pg_code_url(L, C, E, U) : (L = elsewhere, C = "", E = '.pl')
   + exception(error(bad_pgloc, _))
   # "An unknown location is an error.".
