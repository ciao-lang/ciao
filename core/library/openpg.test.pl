:- module('openpg.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for openpg").

:- use_module(library(openpg), [pg_code_url/4]).
pg_code_url(PGLoc, Code, Opts, URL) :- openpg:pg_code_url(PGLoc, Code, Opts, URL).

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "p(X) :- q([X|_]), !.\n", O = [])
   => (U = "https://ciao-lang.org/playground/?code=p%28X%29%20%3A-%20q%28%5BX%7C_%5D%29%2C%20%21.%0A&ext=.pl")
   + not_fails
   # "Reserved characters, parentheses included, are percent-encoded;
   the extension is .pl by default.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "% ?- p(\"a b\", 'c', #{}).\n", O = [])
   => (U = "https://ciao-lang.org/playground/?code=%25%20%3F-%20p%28%22a%20b%22%2C%20%27c%27%2C%20%23%7B%7D%29.%0A&ext=.pl")
   + not_fails
   # "So are the characters that delimit URLs or their parts.".

:- test pg_code_url(L, C, O, U) : (L = ciaolang, C = "aZ09-._~", O = [])
   => (U = "https://ciao-lang.org/playground/?code=aZ09-._~&ext=.pl")
   + not_fails
   # "Unreserved characters are left as they are.".

:- test pg_code_url(L, C, O, U) : (L = ciaolang, C = "á€", O = [])
   => (U = "https://ciao-lang.org/playground/?code=%C3%A1%E2%82%AC&ext=.pl")
   + not_fails
   # "Text read from a source file is UTF-8, and each byte is encoded.".

:- test pg_code_url(L, C, O, U) : (L = ciaolang, C = [8364], O = [])
   => (U = "https://ciao-lang.org/playground/?code=%E2%82%AC&ext=.pl")
   + not_fails
   # "A code above 255 is encoded as the UTF-8 of that code point.".

:- test pg_code_url(L, C, O, U) : (L = local, C = "", O = [ext('.md')])
   => (U = "http://localhost:8001/playground/?code=&ext=.md")
   + not_fails
   # "The location and the extension are those given.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "a.", O = [filename('examples/app (v2).pl')])
   => (U = "https://ciao-lang.org/playground/?code=a.&ext=.pl&filename=examples%2Fapp%20%28v2%29.pl")
   + not_fails
   # "The file name follows the extension, encoded as the code.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "a.", O = [filename("nb.md"), ext(".md")])
   => (U = "https://ciao-lang.org/playground/?code=a.&ext=.md&filename=nb.md")
   + not_fails
   # "The name and the extension can also be strings, in any order.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "a.", O = [menus(hidden), ext('.md'), layout('E,Pw'), filename("nb.md")])
   => (U = "https://ciao-lang.org/playground/?code=a.&ext=.md&filename=nb.md&layout=E%2CPw&menus=hidden")
   + not_fails
   # "How the playground is shown follows the name, in the order of the
   playground, whatever that of the options.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "a.", O = [page(2), slides("yes"), presentation(no)])
   => (U = "https://ciao-lang.org/playground/?code=a.&ext=.pl&presentation=no&slides=yes&page=2")
   + not_fails
   # "The page can be a number, the others strings or atoms.".

:- test pg_code_url(L, C, O, U)
   : (L = ciaolang, C = "a.", O = [theme(dark), layout('E')])
   => (U = "https://ciao-lang.org/playground/?code=a.&ext=.pl&layout=E&theme=dark")
   + not_fails
   # "The theme goes last.".

:- test pg_code_url(L, C, O, U) : (L = elsewhere, C = "", O = [])
   + exception(error(bad_pgloc, _))
   # "An unknown location is an error.".
