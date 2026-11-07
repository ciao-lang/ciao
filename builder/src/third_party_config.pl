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
    % TODO: do not use foreign_config_tool? use third party decls instead?
    (Bundle as bundledef_config).foreign_config_tool(Foreign, CfgTool),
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

:- export(foreign_dep_choice/2).
% Choice: how Bundle gets its foreign dependencies, system, fallback or
% none(Why) (Why a string), for its mode
foreign_dep_choice(Bundle, Choice) :-
    current_bundle_flag(Bundle:foreign_mode, Mode),
    ( foreign_dep_in_system(Bundle) -> Sys = yes ; Sys = no ),
    ( foreign_dep_fallback(Bundle) -> Fb = yes ; Fb = no ),
    mode_choice(Mode, Sys, Fb, Choice).

mode_choice(system_then_fallback, yes, _, system) :- !.
mode_choice(system_then_fallback, no, yes, fallback) :- !.
mode_choice(system_then_fallback, no, no, none("not found in the system, and no source for this platform")).
mode_choice(only_system, yes, _, system) :- !.
mode_choice(only_system, no, _, none("not found in the system (foreign_mode=only_system)")).
mode_choice(only_fallback, _, yes, fallback) :- !.
mode_choice(only_fallback, _, no, none("no source for this platform (foreign_mode=only_fallback)")).

:- export(foreign_dep_use_fallback/1).
% Bundle (with the flag foreign_mode) uses its own build of its foreign
% dependencies (else the system's, or none)
foreign_dep_use_fallback(Bundle) :-
    current_bundle_flag(Bundle:foreign_mode, _),
    foreign_dep_choice(Bundle, fallback).

foreign_dep_in_system(Bundle) :-
    obj_defines(Bundle, bundledef_config, foreign_dep_preinstalled),
    obj_invoke(Bundle, bundledef_config, foreign_dep_preinstalled).

% Every block foreign_dep(L) { ... } of Bundle has a source for the
% platform (source_url(Platform, URL), or source_url(URL))
foreign_dep_fallback(Bundle) :-
    obj_defines(Bundle, bundledef_config, foreign_dep(_, _)),
    get_platform(Platform),
    \+ ( obj_invoke(Bundle, bundledef_config, foreign_dep(_, D)),
          \+ ( obj_invoke(D, foreign_dep, source_url(Platform, _))
              ; obj_invoke(D, foreign_dep, source_url(_)) ) ).
