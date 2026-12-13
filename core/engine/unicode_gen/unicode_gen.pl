:- module(_, [], [fsyntax, foreign_interface]).

%! \title Generator of Unicode tables for Ciao
%  \author Jose F. Morales
%
%  \module This module generates the Unicode tables for dealing with
%  Ciao source code in Unicode (see
%  [[https://www.unicode.org/reports/tr44/]] for details). It has two
%  parts:
%   - Parsing Unicode databases and generate our own classification
%     for Ciao.
%   - Encoding of tables as a four-level table: rows of group
%     numbers, groups of block numbers, and blocks of 4-bit classes,
%     with equal rows, groups and blocks stored once (around 10KB).
%
%  A lookup of the Ciao class of a rune (see `engine/rune.c`) reads
%  the four levels, with no search.
%
%  ## Character classification for Ciao source code
%
%  The Unicode Standard Annex 31
%  ([[https://unicode.org/reports/tr31/#Case_and_Stability]]) deals
%  with the use of Unicode in identifiers for programming languages.
%  In Ciao we use extend the identifier syntax as follows:
%  
%   - Identifiers can begin with `XID_Start` characters and must be
%     followed with zero or more `XID_Continue` (see the Unicode
%     Derived Core Properties), extended with categorty `No`.
%     Variables are those identifiers that start with characters
%     in the `Lu` category.
%
%   - Use `Z*` as layout characters, as well as other control
%     characters (`Cc` categoty) with bidirectional category `WS`
%     (whitespace), `S` (segment separator), or `B` (paragraph
%     separator).
%
%   - Use `S*` (`Sm`, `Sc`, `Sk`, `So`) and `P*` (`Pc`, `Pd`, `Ps`, `Pe`,
%     `Pi`, `Pf`, `Po`) as symbols.

% TODO: read DerivedCoreProperties, implement changes in tokenizer.pl, commit

:- use_module(library(format)).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(system)).
:- use_module(library(http_get)).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).

% ---------------------------------------------------------------------------
%! # Unicode databases

% The version of Unicode of the tables (the flag unicode_syntax_version)
unicode_version('18.0.0').

% Unicode Character Database (UnicodeData.txt)
db_file('UnicodeData.txt').
% Derived Properties (for XID_Start, XID_Continue)
db_file('DerivedCoreProperties.txt').
% Mirrored characters (for the bracket pairs)
db_file('BidiMirroring.txt').

db_url(URL, File) :-
    unicode_version(V),
    db_file(File),
    atom_concat(['http://www.unicode.org/Public/', V, '/ucd/', File], URL).

% Ensure that databases are available
ensure_db :-
    ( db_url(URL, File),
      ( file_exists(File) ->
          true
      ; format("Fetching ~w...~n", [URL]),
        http_get(URL, file(File))
      ),
      fail
    ; true
    ).
  
% ---------------------------------------------------------------------------
%! # Generate `unicode_tbl.h`

:- use_foreign_source(unicode_gen).

:- trust pred read_unicode_db(go(R)) :: c_int + (returns(R), foreign).
:- trust pred classify_unicode(go(R)) :: c_int + (returns(R), foreign).
:- trust pred gen_tables(go(R)) :: c_int + (returns(R), foreign).
:- trust pred print_tables(in(F),in(V),go(R)) :: atm * atm * c_int + (returns(R), foreign).

:- export(prepare_tables/0).
prepare_tables :-
    bundle_path(core, 'engine/unicode_gen', D),
    working_directory(ThisDir, D),
    ensure_db,
    read_unicode_db(1),
    classify_unicode(1),
    gen_tables(1),
    working_directory(_, ThisDir).

:- export(gen/0).
:- pred gen # "Prepare tables and write @tt{unicode_tbl.h}".
gen :-
    prepare_tables,
    bundle_path(core, 'engine/ciao/unicode_tbl.h', TBL),
    unicode_version(V),
    print_tables(TBL, V, 1).

% ---------------------------------------------------------------------------
%! # Support for testing

% Version using input table (not compressed)
:- export(gen_rune_class/2).
:- trust pred gen_rune_class(in(R), go(T)) :: c_int * c_int + (returns(T), foreign).

