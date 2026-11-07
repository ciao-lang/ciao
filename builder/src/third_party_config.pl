:- module(third_party_config, [], [assertions, basicmodes, fsyntax, dcg, hiord, ciaobld(bundledef_calls)]).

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
:- use_module(ciaobld(third_party_install), [third_party_path/2]).

% (Support for GNU pkg-config based libraries)

:- export(foreign_config_str/4).
% The configuration for foreign library @var{Foreign} from bundle
% @var{Bundle} has value @var{Value} (as a string) for variable @var{Var}.
foreign_config_str(Bundle, Foreign, Var, Value) :-
    ( foreign_config_tool_path(Bundle, Foreign, CfgToolPath) -> true
    ; throw(error(missing_foreign_config_tool(Bundle,Foreign), foreign_config_str/4))
    ),
    ( foreign_dep_use_fallback(Bundle),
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
foreign_config_tool_path(Bundle, Foreign, CfgToolPath) :-
    config_tool_of(Bundle, Foreign, CfgTool),
    ( foreign_dep_use_fallback(Bundle) ->
        % Look in third-party bin
        third_party_path(bindir, ThirdPartyBinDir),
        path_concat(ThirdPartyBinDir, CfgTool, CfgToolPath),
        file_exists(CfgToolPath)
    ; find_executable(CfgTool, CfgToolPath)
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
% For a bundle with :- foreign_dep_flags (see
% bundlehooks/third_party_flags.pl): its flag foreign_mode, the system's
% copy (its hook foreign_dep_preinstalled), and a fallback (our own
% build: every block foreign_dep(L) { ... } has a source for the
% platform)

:- use_module(library(objtraits/objtraits_rt), [obj_defines/3, obj_invoke/3]).
:- use_module(engine(system_info), [get_platform/1]).
:- use_module(library(lists), [member/2]).
:- use_module(library(version_strings), [version_compare/3]).
:- use_module(library(aggregates), [findall/3]).

:- export(foreign_dep_choice/2).
% Choice: how Bundle gets its foreign dependencies, system, fallback or
% none(Why) (Why a string), for its mode
foreign_dep_choice(Bundle, Choice) :-
    current_bundle_flag(Bundle:foreign_mode, Mode),
    ( foreign_dep_in_system(Bundle) -> Sys = yes ; Sys = no ),
    ( foreign_dep_fallback(Bundle) -> Fb = yes ; Fb = no ),
    mode_choice(Mode, Sys, Fb, Choice0),
    ( Choice0 = none(Why0) ->
        atom_codes(Bundle, BCs),
        Choice = none(~append(Why0, ~append("; see ciao foreign:info ", BCs)))
    ; Choice = Choice0
    ).

mode_choice(system_then_fallback, yes, _, system) :- !.
mode_choice(system_then_fallback, no, yes, fallback) :- !.
mode_choice(system_then_fallback, no, no, none("no usable copy in the system, and no source for this platform")).
mode_choice(only_system, yes, _, system) :- !.
mode_choice(only_system, no, _, none("no usable copy in the system (foreign_mode=only_system)")).
mode_choice(only_fallback, _, yes, fallback) :- !.
mode_choice(only_fallback, _, no, none("no source for this platform (foreign_mode=only_fallback)")).

:- export(foreign_dep_use_fallback/1).
% Bundle (with the flag foreign_mode) uses its own build of its foreign
% dependencies (else the system's, or none)
foreign_dep_use_fallback(Bundle) :-
    current_bundle_flag(Bundle:foreign_mode, _),
    foreign_dep_choice(Bundle, fallback).

% The system has a usable copy of every foreign dependency of Bundle
% (see foreign_dep_usable/2); with no detection in its blocks, what its
% hook foreign_dep_preinstalled says (if any)
foreign_dep_in_system(Bundle) :-
    Us = ~findall(U, ( foreign_dep_block(Bundle, L, _),
                       foreign_dep_usable(Bundle:L, U) )),
    ( member(U0, Us), U0 \== no_detection ->
        \+ ( member(U, Us), U \== yes )
    ; obj_defines(Bundle, bundledef_config, foreign_dep_preinstalled),
      obj_invoke(Bundle, bundledef_config, foreign_dep_preinstalled)
    ).

:- export(foreign_dep_usable/2).
% U: whether the system's copy of Bundle:L can be used: yes, too_old(V,
% Req) (its version V is older than version(Req) of the block, the
% oldest accepted), not_found, or no_detection (a version that is
% unknown or cannot be compared is accepted)
foreign_dep_usable(Ref, U) :-
    foreign_dep_detect(Ref, D),
    ( D = found(_, V) ->
        ( Ref = Bundle:L,
          foreign_dep_block(Bundle, L, Dat),
          obj_invoke(Dat, foreign_dep, version(Req)),
          V \== unknown,
          catch(version_compare(<, V, Req), _, fail) ->
            U = too_old(V, Req)
        ; U = yes
        )
    ; U = D
    ).

% The block foreign_dep(L) { ... } of Bundle, with datum Dat
foreign_dep_block(Bundle, L, Dat) :-
    obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
    obj_invoke(Bundle, bundledef_config, foreign_dep(L, Dat)).

:- export(foreign_dep_detect/2).
% D: the system's copy of the foreign dependency Bundle:L, as its block
% detects it: found(Prefix, Version) (each an atom, or unknown if the
% tool does not give it), not_found, or no_detection (no config_tool/1
% nor pkg_config/1 in the block)
foreign_dep_detect(Bundle:L, D) :-
    foreign_dep_block(Bundle, L, Dat), !,
    ( obj_invoke(Dat, foreign_dep, config_tool(Tool)) ->
        ( find_executable(Tool, Path) ->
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

tool_ok(Path, Args) :-
    catch(process_call(Path, Args, [stdout(null), stderr(null), status(0)]), _, fail).

% The configuration tool of Foreign in Bundle: config_tool/1 of its
% block, else the hook foreign_config_tool/2
config_tool_of(Bundle, Foreign, Tool) :-
    ( foreign_dep_block(Bundle, Foreign, Dat),
      obj_invoke(Dat, foreign_dep, config_tool(Tool0)) ->
        Tool = Tool0
    ; (Bundle as bundledef_config).foreign_config_tool(Foreign, Tool)
    ).

% Every block foreign_dep(L) { ... } of Bundle has a source for the
% platform (see foreign_dep_source/3)
foreign_dep_fallback(Bundle) :-
    obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
    \+ ( foreign_dep_block(Bundle, L, _),
          foreign_dep_source(Bundle, L, none) ).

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
