:- module(openpg, [], [assertions, regtypes, fsyntax]).

:- doc(title, "Open a Ciao playground").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module provides predicates to open documents
   using the Ciao Playground, and to build URLs that open the
   playground with some given code. It relies on @lib{opendoc} to open
   arbritrary URLs.

   This is just a small client library. The playground code is
   distributed seperately in the @tt{ciao_playground} bundle.
").

:- use_module(library(opendoc)).
:- use_module(library(streams), [fixed_absolute_file_name/3]).
:- use_module(library(lists), [member/2, append/3]).
:- use_module(engine(io_basic), [string_bytes/2]).

:- export(pgloc/1).
:- regtype pgloc/1 # "Ciao Playground location:
@begin{itemize}
@item @tt{ciaolang}: alias for @tt{https://ciao-lang.org/playground}
@item @tt{local}: alias for @tt{http://localhost:8001/playground}
  (development local playground, see @tt{ciao-serve-mt})
@end{itemize}
".
pgloc(ciaolang).
pgloc(local).

pg_url(ciaolang, 'https://ciao-lang.org/playground').
pg_url(local, 'http://localhost:8001/playground').

:- export(openpg/1).
:- pred openpg(PGLoc) # "Open a new Ciao Playground".
openpg(PGLoc) :-
    openpg(PGLoc, '').

:- export(openpg/2).
:- pred openpg(PGLoc, Path) # "Open a Ciao Playground from the
   specified location".

openpg(PGLoc, Path) :-
    ( pg_url(PGLoc, URL) -> true
    ; throw(error(bad_pgloc, openpg/2))
    ),
    ( Path = '' ->
        opendoc(URL)
    ; PGLoc = local ->
        Path1 = ~fixed_absolute_file_name(Path, '.'),
        path_split(Path1, _, Name),
        create_site_symlink(Path1, Name),
        URL2 = ~atom_concat(URL, ~atom_concat('#/tmp/', Name)),
        opendoc(URL2)
    ; throw(error(unsupported_path, openpg/2))
    ).

:- export(pg_code_url/4).
:- pred pg_code_url(PGLoc, Code, Opts, URL)
   : (pgloc(PGLoc), string(Code), list(Opts)) => string(URL)
   # "@var{URL} opens the playground at @var{PGLoc} with @var{Code}
   in its editor. The options in @var{Opts} are:

   @begin{description}

   @item{@tt{ext(}@em{Ext}@tt{)}} the file extension that sets the mode
   of the playground: @tt{'.pl'} (the default) for a program, @tt{'.md'}
   for an active logic document.

   @item{@tt{filename(}@em{Name}@tt{)}} the name of the file the code
   comes from. 

   @item{@tt{layout(}@em{Panes}@tt{)}} the panes shown, with the keys
   of the layout menu of the playground, e.g., @tt{'E,T,Pt'}.

   @item{@tt{presentation(}@em{YesNo}@tt{)}} @tt{yes} or @tt{no}:
   whether it opens in presentation mode. This is done by default for
   a document.

   @item{@tt{menus(}@em{HiddenShown}@tt{)}} @tt{hidden} or @tt{shown}:
   whether the header and the menus above the editor are shown.

   @item{@tt{slides(yes)}} opens the preview of a document in slide
   mode, and, if provided, at the slide given by
   @tt{page(}@em{N}@tt{)} (the first one is 1).

   @item{@tt{theme(}@em{Theme}@tt{)}} @tt{light}, @tt{dark} or
   @tt{system}: the theme it is shown in, instead of the one chosen
   by the reader, which is left as it is.

   @end{description}

   The values of the options can be given as atoms or strings (or a
   number for the page), and are passed as they are, as the fields of
   the same names of the URL, so that it is the playground that checks
   them. @var{Code} (and the name) are strings of UTF-8 bytes, as read from a
   source file or a stream; a code above 255 is taken as a Unicode code
   point. Every byte outside the unreserved characters of RFC 3986
   (letters, digits, and @tt{-._~}) is percent-encoded, so that the URL
   can also be pasted as it is into, e.g., a Markdown link.".

pg_code_url(PGLoc, Code, Opts, URL) :-
    ( pg_url(PGLoc, Base) -> true
    ; throw(error(bad_pgloc, pg_code_url/4))
    ),
    ( member(ext(Ext), Opts) -> true ; Ext = '.pl' ),
    atom_codes(Base, BaseS),
    append(BaseS, "/?code="||Query, URL),
    percent_encode(Code, Query, "&ext="||ExtQuery),
    percent_encode(~text_codes(Ext), ExtQuery, NameQuery),
    ( member(filename(Name), Opts) ->
        NameQuery = "&filename="||NameQuery1,
        percent_encode(~text_codes(Name), NameQuery1, ViewQuery)
    ; NameQuery = ViewQuery
    ),
    view_query([layout, presentation, menus, slides, page, theme], Opts, ViewQuery).

% (in this order, that of attrs_view_query in ciao_playground.js)
view_query([], _, "").
view_query([Key|Keys], Opts, Query) :-
    functor(Opt, Key, 1),
    ( member(Opt, Opts) ->
        arg(1, Opt, Value),
        atom_codes(Key, KeyS),
        append("&"||KeyS, "="||Query1, Query),
        percent_encode(~text_codes(Value), Query1, Query0)
    ; Query0 = Query
    ),
    view_query(Keys, Opts, Query0).

text_codes(T, Cs) :- atom(T), !, atom_codes(T, Cs).
text_codes(N, Cs) :- number(N), !, number_codes(N, Cs).
text_codes(Cs, Cs).

percent_encode([], S, S).
percent_encode([C|Cs], S, S0) :-
    C > 255,
    !,
    string_bytes([C], Bs),
    percent_encode(Bs, S, S1),
    percent_encode(Cs, S1, S0).
percent_encode([B|Bs], S, S0) :-
    ( unreserved(B) ->
        S = [B|S1]
    ; S = [0'%, H, L|S1],
      hex_digit(B >> 4, H),
      hex_digit(B /\ 15, L)
    ),
    percent_encode(Bs, S1, S0).

unreserved(C) :- C >= 0'a, C =< 0'z, !.
unreserved(C) :- C >= 0'A, C =< 0'Z, !.
unreserved(C) :- C >= 0'0, C =< 0'9, !.
unreserved(0'-).
unreserved(0'.).
unreserved(0'_).
unreserved(0'~).

hex_digit(E, C) :-
    N is E,
    ( N < 10 -> C is 0'0 + N ; C is 0'A + N - 10 ).

% ---------------------------------------------------------------------------
% TODO: implement a better way; use FileSystem API?

:- use_module(library(pathnames)).
:- use_module(library(system),[copy_file/3]).
:- use_module(library(system_extra),[mkpath/1]).

:- use_module(ciaobld(config_common), [site_root_dir/1]).

% Create symbolic link under site tmp
create_site_symlink(OrigPath, DestName) :-
    SiteDir = ~site_root_dir,
    TmpSite = ~path_concat(SiteDir, 'tmp'),
    mkpath(TmpSite),
    DestPath = ~path_concat(TmpSite, DestName),
    copy_file(OrigPath, DestPath, [overwrite, symlink]).
