:- module(foreign_config, [], [assertions, basicmodes, fsyntax, dcg, hiord, ciaobld(bundledef_calls)]).

:- doc(title, "Query configuration of third-party components").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module queries configuration values of installed
   third-party libraries (currently only @tt{GNU pkg-config} based
   libraries are supported). These libraries can be available in
   standard locations or auto-installed under @tt{third-party/}.").

:- use_module(library(lists), [append/3]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(pathnames), [path_concat/3, path_split/3]).
:- use_module(library(system), [file_exists/1, find_executable/2, file_property/2]).
:- use_module(library(read), [read/2]).
:- use_module(library(write), [writeq/2, write/2]).
:- use_module(engine(stream_basic), [open/3, close/1]).
:- use_module(engine(io_basic), [nl/1]).
:- use_module(library(parse_shell_args), [parse_shell_args/2]).

:- use_module(library(bundle/bundle_flags), [current_bundle_flag/2]).
:- use_module(ciaobld(foreign_install), [third_party_path/2]).

% (Support for GNU pkg-config based libraries)

:- export(foreign_config_str/4).
% The configuration for foreign library @var{Foreign} from bundle
% @var{Bundle} has value @var{Value} (as a string) for variable @var{Var}.
foreign_config_str(Bundle, Foreign, Var, Value) :-
    ( foreign_config_tool_path(Bundle, Foreign, CfgToolPath) -> true
    ; throw(error(missing_foreign_config_tool(Bundle,Foreign), foreign_config_str/4))
    ),
    ( foreign_dep_use_own(Bundle:Foreign),
      answers_file(CfgToolPath, File) ->
        recorded_answer(File, CfgToolPath, Var, Value)
    ; tool_answer(CfgToolPath, Var, Value)
    ).

tool_answer(CfgToolPath, Var, Value) :-
    process_call(CfgToolPath, [~atom_concat('--', Var)],
           [stdout(line(Value)), status(0)]).

% The answers of the configuration tool of a package installed under
% third-party/ are recorded in its store directory, with the
% third-party prefix as a placeholder: a moved tree reuses them instead
% of running the tool (whose paths are those of the old location), and
% a reinstalled package records them again.

% (third-party/bin/Tool is a relative link to ../store/<pkg>/bin/Tool)
answers_file(CfgToolPath, File) :-
    file_property(CfgToolPath, linkto(Target)),
    path_split(CfgToolPath, BinDir, Tool),
    path_concat(BinDir, Target, ToolInStore),
    path_split(ToolInStore, PkgBinDir, _),
    path_split(PkgBinDir, PkgDir, _),
    path_concat(PkgDir, ~atom_concat(Tool, '.answers'), File).

recorded_answer(File, CfgToolPath, Var, Value) :-
    third_party_path(prefix, Prefix),
    atom_codes(Prefix, PrefixCs),
    ( file_exists(File), read_answer(File, Var, Recorded) -> true
    ; tool_answer(CfgToolPath, Var, Value0),
      replace_all(Value0, PrefixCs, ~placeholder, Recorded),
      atom_codes(RecordedAtm, Recorded),
      open(File, append, S),
      writeq(S, answer(Var, RecordedAtm)), write(S, '.'), nl(S),
      close(S)
    ),
    replace_all(Recorded, ~placeholder, PrefixCs, Value).

placeholder := "$(CIAO_THIRDPARTY)".

read_answer(File, Var, Value) :-
    open(File, read, S),
    ( repeat,
        read(S, T),
        ( T = end_of_file -> !, fail
        ; T = answer(Var, Atm) -> !, atom_codes(Atm, Value)
        ; fail
        )
    -> close(S)
    ; close(S), fail
    ).

% Ys is Xs with every occurrence of From replaced by To
replace_all(Xs, From, To, Ys) :-
    ( append(From, Rest, Xs), From \= [] ->
        append(To, Ys0, Ys),
        replace_all(Rest, From, To, Ys0)
    ; Xs = [X|Xs1] ->
        Ys = [X|Ys1],
        replace_all(Xs1, From, To, Ys1)
    ; Ys = []
    ).

% TODO: cache path
% The path of config_tool/1 of the block of Foreign: in the third-party
% bin directory for our own build, else the system's (see
% foreign_dep_path/2)
foreign_config_tool_path(Bundle, Foreign, CfgToolPath) :-
    foreign_dep_block(Bundle, Foreign, Dat),
    obj_invoke(Dat, foreign_dep, config_tool(CfgTool)),
    ( foreign_dep_use_own(Bundle:Foreign) ->
        % Look in third-party bin
        third_party_path(bindir, ThirdPartyBinDir),
        path_concat(ThirdPartyBinDir, CfgTool, CfgToolPath),
        file_exists(CfgToolPath)
    ; foreign_dep_path(Bundle:Foreign, CfgToolPath)
    ).

:- export(foreign_config_version/3).
foreign_config_version(Bundle, Foreign, Version) :-
    foreign_config_str(Bundle, Foreign, 'version', Str),
    parse_version(Version, Str, _).

% Parse dot separated numbers, drop non-numeric parts (E.g., "1.3pre" -> [1,3])
parse_version([X|Xs]) -->
    parse_num(Cs), { number_codes(X, 10, Cs) },
    ( skip_dot -> parse_version(Xs) ; { Xs = [] } ).

parse_num([C|Cs]) --> [C], { digit(C) }, parse_num0(Cs).

parse_num0([]) --> !.
parse_num0([C|Cs]) --> [C], { digit(C) }, parse_num0(Cs).

digit(C) :- C >= 0'0, C =< 0'9.

skip_dot --> ".", !.
skip_dot --> [_], skip_dot.

:- export(foreign_config_atmlist/4).
% Like @pred{foreign_config_str/4} but parses the value as a list of
% atoms using @pred{parse_shell_args/2}.
foreign_config_atmlist(Bundle, ForeignConfig, Var, Args) :-
    foreign_config_str(Bundle, ForeignConfig, Var, Val),
    atom_codes(X, Val),
    parse_shell_args(X, Args).

:- export(foreign_config_atm/4).
% Like @pred{foreign_config_str/4} but obtains an atom as value
foreign_config_atm(Bundle, ForeignConfig, Var, Val) :-
    foreign_config_str(Bundle, ForeignConfig, Var, Val0),
    atom_codes(Val, Val0).

% ---------------------------------------------------------------------------
:- doc(section, "How foreign dependencies are obtained").
% For each block foreign_dep(L) { ... } of a bundle (see
% bundlehooks/foreign_dep_flags.pl): its flag L.origin, the system's
% copy (detected by the block), our own build (a source for the platform
% in the block), and the blocks it depends on (depends/1; one copy of
% each in the bundle: a system copy brings the system's copies of its
% dependencies)

:- use_module(library(objtraits/objtraits_rt), [obj_defines/3, obj_invoke/3]).
:- use_module(engine(system_info), [get_platform/1]).
:- use_module(library(lists), [member/2, list_concat/2]).
:- use_module(library(version_strings), [version_compare/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [dep_flag/3]).
:- use_module(ciaobld(foreign_custom), [package_manager/2]).

:- export(foreign_dep_origin/2).
% Mode: the value of the flag L.origin of Bundle:L (fails if it is not
% configured)
foreign_dep_origin(Bundle:L, Mode) :-
    current_bundle_flag(Bundle:(~dep_flag(origin, L)), Mode).

:- export(foreign_dep_choice/2).
% Choice: how Bundle:L (a block of Bundle; enumerated if L is unbound)
% is obtained: system, own, system(with(U)) (an indirect block, with the
% system's copy of the block U that depends on it), not_needed (an
% indirect block that no block built here needs), or none(Why) (Why a
% string); fails if its flag L.origin is not configured.  The blocks
% that depend on an indirect one are decided first.
foreign_dep_choice(Bundle:L, Choice) :-
    foreign_dep_block(Bundle, L, _),
    foreign_dep_mode(Bundle:L, Mode, Fixed),
    ( foreign_dep_indirect(Bundle, L) ->
        Us = ~findall(U-C, ( foreign_dep_user(Bundle, L, U),
                             foreign_dep_choice(Bundle:U, C) )),
        ( member(_-own, Us) -> decide(Bundle, L, Mode, Fixed, Choice)
        ; member(U-C, Us), system_choice(C) -> Choice = system(with(U))
        ; Choice = not_needed
        )
    ; decide(Bundle, L, Mode, Fixed, Choice)
    ).

:- export(foreign_dep_mode/3).
% Mode: how Bundle:L may be obtained: its flag L.origin (Fixed = no), or
% fixed by its block (Fixed = yes): only_own with no detection,
% only_system with no source (e.g., a command); fails if the flag is not
% configured
foreign_dep_mode(Bundle:L, Mode, Fixed) :-
    ( \+ foreign_dep_has_detection(Bundle, L) -> Mode = only_own, Fixed = yes
    ; \+ foreign_dep_has_source(Bundle, L) -> Mode = only_system, Fixed = yes
    ; foreign_dep_origin(Bundle:L, Mode), Fixed = no
    ).

:- export(foreign_dep_has_detection/2).
% The block of Bundle:L detects the system's copy (config_tool/1,
% pkg_config/1 or cmd/1; the same test gives a block its flag in
% bundlehooks_tr)
foreign_dep_has_detection(Bundle, L) :-
    foreign_dep_block(Bundle, L, D),
    ( obj_invoke(D, foreign_dep, config_tool(_))
    ; obj_invoke(D, foreign_dep, pkg_config(_))
    ; obj_invoke(D, foreign_dep, cmd(_))
    ), !.

:- export(foreign_dep_has_source/2).
% The block of Bundle:L can be built here, for some platform
% (source_url/1,2, or packages of a package manager; as in
% bundlehooks_tr)
foreign_dep_has_source(Bundle, L) :-
    foreign_dep_block(Bundle, L, D),
    ( obj_invoke(D, foreign_dep, source_url(_))
    ; obj_invoke(D, foreign_dep, source_url(_, _))
    ; obj_invoke(D, foreign_dep, package(_))
    ), !.

:- export(foreign_dep_packages/4).
% The block of Bundle:L is the packages Ps (non empty) of the package
% manager M (its build_system(M))
foreign_dep_packages(Bundle, L, M, Ps) :-
    foreign_dep_block(Bundle, L, D),
    findall(P, obj_invoke(D, foreign_dep, package(P)), Ps),
    Ps = [_|_],
    ( obj_invoke(D, foreign_dep, build_system(M0)) -> M = M0 ; M = unknown ).

system_choice(system).
system_choice(system(_)).

% Choice of Bundle:L for its mode Mode (Fixed: see foreign_dep_mode/3);
% a reason ends with the comment/1 of the block and its flag, if any
decide(Bundle, L, Mode, Fixed, Choice) :-
    system_status(Bundle, L, Sys),
    own_status(Bundle, L, Own),
    mode_choice(Mode, Sys, Own, Choice0),
    ( Choice0 = none(Why) ->
        foreign_dep_block(Bundle, L, D),
        ( obj_invoke(D, foreign_dep, comment(C)) -> Ns0 = [C] ; Ns0 = [] ),
        ( Fixed = no ->
            append(Ns0, [~list_concat([~atom_codes(~dep_flag(origin, L)), "=", ~atom_codes(Mode)])], Ns)
        ; Ns = Ns0
        ),
        ( Ns = [] -> Choice = none(Why)
        ; Choice = none(~list_concat([Why, " (", ~join(Ns), ")"]))
        )
    ; Choice = Choice0
    ).

join([X]) := X :- !.
join([X|Xs]) := ~list_concat([X, "; ", ~join(Xs)]).

mode_choice(system_then_own, yes, _, system) :- !.
mode_choice(system_then_own, no(_), yes, own) :- !.
mode_choice(system_then_own, no(Why), no(Why2), none(~list_concat([Why, ", and ", Why2]))).
mode_choice(only_system, yes, _, system) :- !.
mode_choice(only_system, no(Why), _, none(Why)).
mode_choice(only_own, _, yes, own) :- !.
mode_choice(only_own, _, no(Why), none(Why)).

% S: whether our own build of Bundle:L can be done here, yes or no(Why):
% the packages of a known package manager whose command is in the PATH,
% or a source for this platform
own_status(Bundle, L, S) :-
    ( foreign_dep_packages(Bundle, L, M, _) ->
        ( \+ package_manager(M, _) ->
            S = no(~list_concat(["unknown package manager ", ~atom_codes(M)]))
        ; package_manager(M, Cmd), \+ find_executable(Cmd, _) ->
            S = no(~list_concat(["its packages need the command ", ~atom_codes(Cmd), ", which is not in the PATH"]))
        ; S = yes
        )
    ; foreign_dep_source(Bundle, L, source(_)) -> S = yes
    ; S = no("no source for this platform")
    ).

% S: whether the system's copy of Bundle:L can be used, yes or no(Why):
% it is usable (see foreign_dep_usable/2), and so is the system's copy
% of each of its dependencies D (the one it was built with): D.origin is
% not only_own, and D is detected in the system if something else uses
% it (D is not indirect, or another block depends on it)
system_status(Bundle, L, S) :-
    Ds = ~foreign_dep_depends(Bundle, L),
    ( foreign_dep_usable(Bundle:L, U), U \== yes ->
        S = no(~unusable_why(Bundle, L, U))
    ; member(D, Ds), foreign_dep_mode(Bundle:D, only_own, _) ->
        S = no(~list_concat(["its system copy needs ", ~atom_codes(D),
                             " from the system, but ", ~atom_codes(~dep_flag(origin, D)), "=only_own"]))
    ; member(D, Ds), shared_dep(Bundle, D),
      \+ foreign_dep_usable(Bundle:D, yes) ->
        S = no(~list_concat(["its system copy needs ", ~atom_codes(D),
                             " from the system, which has no usable copy"]))
    ; S = yes
    ).

% Why the system's copy of Bundle:L is not usable (U from
% foreign_dep_usable/2)
unusable_why(_, _, too_old(V, Req)) :=
    ~list_concat(["the system has version ", ~atom_codes(V), ", older than ", ~atom_codes(Req)]) :- !.
unusable_why(Bundle, L, no_version(V)) :=
    ~list_concat(["the version of the system's copy cannot be read (",
                  ~version_query(Bundle, L, V), ")"]) :- !.
unusable_why(Bundle, L, not_found) :=
    ~list_concat(["the command ", ~atom_codes(Name), " was not found (flag ",
                  ~atom_codes(Bundle), ":", ~atom_codes(~dep_flag(path, L)), ")"]) :-
    foreign_dep_block(Bundle, L, Dat),
    tool_name(Dat, Name), !.
unusable_why(_, _, _) := "no usable copy in the system".

:- export(version_query/4).
% The command that gives the version of the system's copy of Bundle:L,
% and what it gave (V, if not unknown), as a string for messages
version_query(Bundle, L, V) := Q :-
    foreign_dep_block(Bundle, L, Dat),
    ( obj_invoke(Dat, foreign_dep, pkg_config(Name)) ->
        Q0 = ~list_concat(["pkg-config --modversion ", ~atom_codes(Name)])
    ; tool_name(Dat, Name),
      Q0 = ~list_concat([~atom_codes(Name), " --version"])
    ),
    ( V == unknown -> Q = Q0
    ; Q = ~list_concat([Q0, " gives '", ~atom_codes(V), "'"])
    ).

% V is a version that can be compared (see version_strings): numbers
% separated by dots, optionally followed by -Pre (e.g., 6.0.13,
% 2.1.0-rc1); not unknown, nor text that a tool printed instead
version_number(V) :-
    V \== unknown,
    atom_codes(V, Cs),
    dotted_number(Cs, Rest),
    ( Rest = [] -> true ; Rest = [0'-, _|_] ).

dotted_number(Cs, Rest) :-
    digits1(Cs, Cs1),
    ( Cs1 = [0'., C|Cs2], digit(C) -> dotted_number([C|Cs2], Rest)
    ; Rest = Cs1
    ).

digits1([C|Cs], Rest) :- digit(C), digits0(Cs, Rest).

digits0([C|Cs], Rest) :- digit(C), !, digits0(Cs, Rest).
digits0(Cs, Cs).

% Something besides one block uses Bundle:D
shared_dep(Bundle, D) :- \+ foreign_dep_indirect(Bundle, D), !.
shared_dep(Bundle, D) :- findall(U, foreign_dep_user(Bundle, D, U), [_,_|_]).

:- export(foreign_dep_depends/3).
% Ds: the blocks that our build of Bundle:L needs (its depends/1, else [])
foreign_dep_depends(Bundle, L, Ds) :-
    foreign_dep_block(Bundle, L, Dat),
    ( obj_invoke(Dat, foreign_dep, depends(Ds0)) -> Ds = Ds0 ; Ds = [] ).

:- export(foreign_dep_indirect/2).
% Bundle uses Bundle:L only through the blocks that depend on it
foreign_dep_indirect(Bundle, L) :-
    foreign_dep_block(Bundle, L, Dat),
    obj_invoke(Dat, foreign_dep, indirect).

:- export(foreign_dep_user/3).
% The block U of Bundle depends on D (enumerated)
foreign_dep_user(Bundle, D, U) :-
    foreign_dep_block(Bundle, U, _),
    member(D, ~foreign_dep_depends(Bundle, U)).

:- export(foreign_dep_use_own/1).
% Bundle:L is obtained by our own build (L unbound: some foreign
% dependency of Bundle is)
foreign_dep_use_own(Bundle:L) :-
    foreign_dep_choice(Bundle:L, own), !.

:- export(foreign_dep_can_enable/2).
% R: whether Bundle can be enabled for its foreign dependencies: yes,
% or no(Why) for the first block whose choice is none(Why0)
foreign_dep_can_enable(Bundle, R) :-
    ( foreign_dep_choice(Bundle:L, none(Why0)) ->
        R = no(~list_concat([~atom_codes(L), ": ", Why0,
                             "; see ciao foreign:info ", ~atom_codes(Bundle)]))
    ; R = yes
    ).

:- export(foreign_dep_usable/2).
% U: whether the system's copy of Bundle:L can be used: yes, too_old(V,
% Req) (its version V is older than version(Req) of the block, the
% oldest accepted), no_version(V) (the block has version(Req) but the
% version V is unknown or not a version, see version_number/1),
% not_found, or no_detection
foreign_dep_usable(Ref, U) :-
    foreign_dep_detect(Ref, D),
    ( D = found(_, V) ->
        ( Ref = Bundle:L,
          foreign_dep_block(Bundle, L, Dat),
          obj_invoke(Dat, foreign_dep, version(Req)) ->
            ( version_number(V),
              catch(version_compare(C, V, Req), _, fail) ->
                ( C = (<) -> U = too_old(V, Req) ; U = yes )
            ; U = no_version(V)
            )
        ; U = yes
        )
    ; U = D
    ).

:- export(foreign_dep_block/3).
% The block foreign_dep(L) { ... } of Bundle, with datum Dat (enumerated
% if L is unbound)
foreign_dep_block(Bundle, L, Dat) :-
    obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
    obj_invoke(Bundle, bundledef_config, foreign_dep(L, Dat)).

:- export(foreign_dep_path/2).
% Path: the system's tool of the block of Bundle:L (see tool_name/2):
% its flag L.path (empty: not found), else (not configured yet) the
% name in the block, found with find_executable/2
foreign_dep_path(Bundle:L, Path) :-
    foreign_dep_block(Bundle, L, Dat),
    tool_name(Dat, Name),
    ( current_bundle_flag(Bundle:(~dep_flag(path, L)), P) -> P \== ''
    ; P = Name
    ),
    find_executable(P, Path).

:- export(foreign_dep_search/2).
% V: the default of the flag L.path of Bundle (see foreign_dep_flags),
% the tool of its block found with find_executable/2, else ''
foreign_dep_search(Bundle:L, V) :-
    ( foreign_dep_block(Bundle, L, Dat),
      tool_name(Dat, Name),
      find_executable(Name, P) ->
        V = P
    ; V = ''
    ).

% Name: the tool of the block Dat, its config_tool/1 or cmd/1 (a block
% has at most one, see bundlehooks_tr)
tool_name(Dat, Name) :- obj_invoke(Dat, foreign_dep, config_tool(Name)), !.
tool_name(Dat, Name) :- obj_invoke(Dat, foreign_dep, cmd(Name)).

:- export(foreign_dep_detect/2).
% D: the system's copy of the foreign dependency Bundle:L, as its block
% detects it: found(Prefix, Version) (each an atom, or unknown if the
% tool does not give it; for a command, no prefix, and the version only
% for a block with version/1), not_found, or no_detection (no
% config_tool/1, pkg_config/1 nor cmd/1 in the block)
foreign_dep_detect(Bundle:L, D) :-
    foreign_dep_block(Bundle, L, Dat), !,
    ( obj_invoke(Dat, foreign_dep, config_tool(_)) ->
        ( foreign_dep_path(Bundle:L, Path) ->
            D = found(~tool_value(Path, ['--prefix']), ~tool_value(Path, ['--version']))
        ; D = not_found
        )
    ; obj_invoke(Dat, foreign_dep, pkg_config(Name)) ->
        ( find_executable('pkg-config', PC),
          tool_ok(PC, ['--exists', Name]) ->
            D = found(~tool_value(PC, ['--variable=prefix', Name]),
                      ~tool_value(PC, ['--modversion', Name]))
        ; D = not_found
        )
    ; obj_invoke(Dat, foreign_dep, cmd(_)) ->
        ( foreign_dep_path(Bundle:L, Path) ->
            ( obj_invoke(Dat, foreign_dep, version(_)) -> V = ~cmd_version(Path)
            ; V = unknown
            ),
            D = found(unknown, V)
        ; D = not_found
        )
    ; D = no_detection
    ).

% The first line of the output of Path with Args, as an atom (unknown if
% it fails or prints nothing)
tool_value(Path, Args) := V :-
    ( catch(process_call(Path, Args, [stdout(line(Cs)), stderr(null), status(0)]), _, fail),
      Cs = [_|_] ->
        atom_codes(V, Cs)
    ; V = unknown
    ).

% The version of the command Path: the first number (digits and dots,
% without a final dot) in the first line of Path --version (unknown if
% there is none)
cmd_version(Path) := V :-
    ( catch(process_call(Path, ['--version'],
                         [stdout(line(Cs)), stderr(null), status(0)]), _, fail),
      number_in(Cs, Ns) ->
        atom_codes(V, Ns)
    ; V = unknown
    ).

number_in([C|Cs], V) :- digit(C), !, number_codes0([C|Cs], V).
number_in([_|Cs], V) :- number_in(Cs, V).

number_codes0([C|Cs], [C|V]) :- digit(C), !, number_codes0(Cs, V).
number_codes0([0'., C|Cs], [0'., C|V]) :- digit(C), !, number_codes0(Cs, V).
number_codes0(_, []).

tool_ok(Path, Args) :-
    catch(process_call(Path, Args, [stdout(null), stderr(null), status(0)]), _, fail).

:- export(foreign_dep_source/3).
% Src: source(Version) if the block foreign_dep(L) { ... } of Bundle has
% a source for the platform (source_url(Platform, URL) or
% source_url(URL); Version from version/1, else unknown), else none
foreign_dep_source(Bundle, L, Src) :-
    foreign_dep_block(Bundle, L, D),
    get_platform(Platform),
    ( ( obj_invoke(D, foreign_dep, source_url(Platform, _))
      ; obj_invoke(D, foreign_dep, source_url(_)) ) ->
        ( obj_invoke(D, foreign_dep, version(V0)) -> V = V0 ; V = unknown ),
        Src = source(V)
    ; Src = none
    ).
