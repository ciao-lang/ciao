:- module(_, [], [assertions, nativeprops, datafacts]).

:- doc(title, "Tests for absolute_file_name/2,3 of stream_basic.pl").

:- use_module(engine(stream_basic), [absolute_file_name/2,
    absolute_file_name/3, open/3, close/1]).
:- use_module(library(dynamic/dynamic_rt), [assertz/1]).
:- use_module(library(system), [mktemp_in_tmp/2, delete_file/1,
    make_directory/1, delete_directory/1, working_directory/2]).
:- use_module(library(lists), [append/3]).
:- use_module(library(pathnames), [path_concat/3, path_relocate/4]).
:- use_module(library(dynamic/dynamic_rt), [retract/1]).
:- use_module(library(port_reify), [once_port_reify/2, port_call/1]).

% The fixture, made for each test in a temporary directory Root (and
% removed after it):
%   a.pl, b/b.pl (a module in its own directory), c/ (empty), g/g.po,
%   p (no extension), k.txt; n does not exist.
% Alias tst/1 names Root.  Results are relative to Root (./...).

:- multifile file_search_path/2.
:- dynamic(file_search_path/2).

:- data fixture_root/1.

fixture(Root) :- fixture_root(Root).

% in_fixture(G): G with the fixture, removed after G (also if G fails
% or raises)
in_fixture(G) :-
    make_fixture,
    once_port_reify(G, Port),
    remove_fixture,
    port_call(Port).

make_fixture :-
    mktemp_in_tmp('afn_test_XXXXXX', Root0),
    delete_file(Root0),
    make_directory(Root0),
    working_directory(Old, Root0),
    working_directory(Root, Root),
    touch('a.pl'),
    make_directory(b), touch('b/b.pl'),
    make_directory(c),
    make_directory(g), touch('g/g.po'),
    touch(p),
    touch('k.txt'),
    working_directory(_, Old),
    assertz_fact(fixture_root(Root)),
    assertz(file_search_path(tst, Root)).

remove_fixture :-
    retract_fact(fixture_root(Root)),
    retract(file_search_path(tst, Root)),
    working_directory(Old, Root),
    delete_file('a.pl'),
    delete_file('b/b.pl'), delete_directory(b),
    delete_directory(c),
    delete_file('g/g.po'), delete_directory(g),
    delete_file(p),
    delete_file('k.txt'),
    working_directory(_, Old),
    delete_directory(Root).

touch(F) :- open(F, write, S), close(S).

% afn(Spec, Options, Rel): absolute_file_name/3 of Spec, relative to the
% fixture root
:- export(afn/3).
afn(Spec, Options, Rel) :-
    in_fixture(afn_(Spec, Options, Rel)).

afn_(Spec, Options, Rel) :-
    fixture(Root),
    append(Options, [relative_to(Root)], Options1),
    absolute_file_name(Spec, Abs, Options1),
    path_relocate(Root, '.', Abs, Rel).

% No options: the path as given, existing or not
:- test afn(S, O, R) : (S = a, O = []) => (R = './a') + not_fails.
:- test afn(S, O, R) : (S = n, O = []) => (R = './n') + not_fails.
:- test afn(S, O, R) : (S = 'c/', O = []) => (R = './c') + not_fails.
:- test afn(S, O, R) : (S = tst(n), O = []) => (R = './n') + not_fails
   # "an alias with no match: the name in its first directory".

% file_type(source): the source search
:- test afn(S, O, R) : (S = a, O = [file_type(source)]) => (R = './a.pl') + not_fails.
:- test afn(S, O, R) : (S = b, O = [file_type(source)]) => (R = './b/b.pl') + not_fails
   # "a module in its own directory".
:- test afn(S, O, R) : (S = p, O = [file_type(source)]) => (R = './p') + not_fails.
:- test afn(S, O, R) : (S = n, O = [file_type(source)]) => (R = './n.pl') + not_fails
   # "nothing found and no check: the first candidate".
:- test afn(S, O, R) : (S = c, O = [file_type(source)]) => (R = './c.pl') + not_fails
   # "a directory without its source: the first candidate".
:- test afn(S, O, R) : (S = tst(b), O = [file_type(source), access(read)]) => (R = './b/b.pl') + not_fails.
:- test afn(S, O, R) : (S = g, O = [file_type(source), suffix('.po'), access(exist)])
   => (R = './g/g.po') + not_fails.

% base(Base): the name without the suffix
:- export(afn_base/3).
% afn_base(Spec, Options, RelBase): Base of Spec, relative to the
% fixture root
afn_base(Spec, Options, Rel) :-
    in_fixture(afn_base_(Spec, Options, Rel)).

afn_base_(Spec, Options, Rel) :-
    fixture(Root),
    append(Options, [base(Base), relative_to(Root)], Options1),
    absolute_file_name(Spec, _, Options1),
    path_relocate(Root, '.', Base, Rel).

:- test afn_base(S, O, R) : (S = a, O = [file_type(source)]) => (R = './a') + not_fails.
:- test afn_base(S, O, R) : (S = 'a.pl', O = [file_type(source)]) => (R = './a') + not_fails.
:- test afn_base(S, O, R) : (S = b, O = [file_type(source)]) => (R = './b/b') + not_fails.
:- test afn_base(S, O, R) : (S = p, O = [file_type(source)]) => (R = './p') + not_fails
   # "no suffix: the name itself".
:- test afn_base(S, O, R) : (S = 'k.txt', O = [file_type(source)]) => (R = './k.txt') + not_fails.
:- test afn_base(S, O, R) : (S = n, O = [file_type(source)]) => (R = './n') + not_fails
   # "a made-up name".
:- test afn_base(S, O, R) : (S = g, O = [file_type(source), suffix('.po')]) => (R = './g/g') + not_fails.
:- test afn_base(S, O, R) : (S = a, O = [])
   + exception(error(domain_error(absolute_file_name_option, base(_)), _))
   # "base/1 only with file_type(source)".

% Checks: access(Mode) and file_type(directory)
:- test afn(S, O, R) : (S = c, O = [file_type(source), access(read)])
   + exception(error(existence_error(source_sink, c), _)).
:- test afn(S, O, R) : (S = c, O = [file_type(source), access(read), file_errors(fail)]) + fails.
:- test afn(S, O, R) : (S = tst(c), O = [file_type(source), access(read), file_errors(fail)]) + fails.
:- test afn(S, O, R) : (S = a, O = [access(exist), file_errors(fail)]) + fails
   # "without file_type(source), a.pl is not a candidate of a".
:- test afn(S, O, R) : (S = 'k.txt', O = [access(read)]) => (R = './k.txt') + not_fails.
:- test afn(S, O, R) : (S = c, O = [access(exist), file_errors(fail)]) + fails
   # "a directory is a match only with file_type(directory)".
:- test afn(S, O, R) : (S = c, O = [file_type(directory)]) => (R = './c') + not_fails.
:- test afn(S, O, R) : (S = tst(b), O = [file_type(directory)]) => (R = './b') + not_fails.
:- test afn(S, O, R) : (S = 'k.txt', O = [file_type(directory), file_errors(fail)]) + fails.
:- test afn(S, O, R) : (S = n, O = [file_type(directory)])
   + exception(error(existence_error(source_sink, n), _))
   # "file_type(directory) is always checked".

% absolute_file_name/2: as /3 with no options
:- export(afn2/2).
% afn2(Spec, Rel): absolute_file_name/2 of Spec in the fixture root
afn2(Spec, Rel) :-
    in_fixture(afn2_(Spec, Rel)).

afn2_(Spec, Rel) :-
    fixture(Root),
    working_directory(Old, Root),
    catch(absolute_file_name(Spec, Abs), E, true),
    working_directory(_, Old),
    ( var(E) -> true ; throw(E) ),
    path_relocate(Root, '.', Abs, Rel).

:- test afn2(S, R) : (S = a) => (R = './a') + not_fails
   # "no suffix is added".
:- test afn2(S, R) : (S = 'a.pl') => (R = './a.pl') + not_fails.
:- test afn2(S, R) : (S = b) => (R = './b') + not_fails
   # "a directory is itself".
:- test afn2(S, R) : (S = n) => (R = './n') + not_fails.
:- test afn2(S, R) : (S = tst(a)) => (R = './a') + not_fails.
:- test afn2(S, R) : (S = tst('a.pl')) => (R = './a.pl') + not_fails.
:- test afn2(S, R) : (S = f(a, b))
   + exception(error(domain_error(source_sink, f(a, b)), absolute_file_name/2-1)).

% relative_to(Dir)
:- export(afn_in/3).
% afn_in(Spec, SubDir, Rel): Spec relative to the directory SubDir of
% the fixture
afn_in(Spec, SubDir, Rel) :-
    in_fixture(afn_in_(Spec, SubDir, Rel)).

afn_in_(Spec, SubDir, Rel) :-
    fixture(Root),
    path_concat(Root, SubDir, Dir),
    absolute_file_name(Spec, Abs, [relative_to(Dir)]),
    path_relocate(Root, '.', Abs, Rel).

:- test afn_in(S, D, R) : (S = a, D = b) => (R = './b/a') + not_fails.
:- test afn_in(S, D, R) : (S = tst(a), D = b) => (R = './a') + not_fails
   # "an alias ignores relative_to/1".

% at_bundle(Bundle, Path): Path in the source directory of Bundle
:- export(afn_ends/3).
% afn_ends(Spec, Options, End): the result ends with End
afn_ends(Spec, Options, End) :-
    absolute_file_name(Spec, Abs, Options),
    atom_concat(_, End, Abs).

:- test afn_ends(S, O, E) : (S = at_bundle(core, 'lib/lists'), O = [], E = '/core/lib/lists')
   + not_fails.
:- test afn_ends(S, O, E) : (S = at_bundle(core, lib/lists), O = [file_type(source), access(read)],
     E = '/core/lib/lists.pl') + not_fails.
:- test afn_ends(S, O, E) : (S = at_bundle(core, '.'), O = [file_type(directory)], E = '/core')
   + not_fails.
:- test afn_ends(S, O, E) : (S = at_bundle(nosuchbundle, x), O = [], E = x)
   + exception(error(existence_error(source_sink, at_bundle(nosuchbundle, x)), _))
   # "an unknown bundle has no directory".
:- test afn_ends(S, O, E) : (S = at_bundle(nosuchbundle, x), O = [file_errors(fail)], E = x)
   + fails.

% Errors
:- test afn(S, O, R) : (S = a, O = [bogus])
   + exception(error(domain_error(absolute_file_name_option, bogus), _)).
:- test afn(S, O, R) : (S = a, O = [access(bogus)])
   + exception(error(domain_error(absolute_file_name_option, access(bogus)), _)).
:- test afn(S, O, R) : (S = a, O = [suffix('.po')])
   + exception(error(domain_error(absolute_file_name_option, suffix('.po')), _))
   # "suffix/1 only with file_type(source)".
:- test afn(S, O, R) : (S = f(a, b), O = [])
   + exception(error(domain_error(source_sink, f(a, b)), _)).
