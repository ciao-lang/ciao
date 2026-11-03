:- module(third_party_custom, [], [assertions, basicmodes, fsyntax, hiord]).

:- doc(title, "Installation of custom third-party components").
:- doc(author, "The Ciao Development Team").

:- doc(module, "This module implements installation of third-party
   components using custom installers (e.g., manual, @tt{npm},
   etc.)").

% ---------------------------------------------------------------------------

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [append/3]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(library(format), [format/3]).
%
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(system), [find_executable/2, file_exists/1, working_directory/2, cd/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(port_reify)).
%
:- use_module(ciaobld(third_party_install), [third_party_path/2]).
:- use_module(ciaobld(bundlehooks/bundleobj_rt), [obj_invoke/3]).

:- export(third_party_custom_install/1).
% Other installation methods for third party code
third_party_custom_install(Bundle) :-
    check_foreign_cmd(Bundle),
    findall(X, obj_invoke(Bundle, bundledef_config, foreign_dep(npm, X, _)), As),
    install_npm_deps(As).

% Check that foreign commands are available (where no automatic
% installation is available)
check_foreign_cmd(Bundle) :-
    ( % (failure-driven loop)
      obj_invoke(Bundle, bundledef_config, foreign_dep(cmd, Cmd, Desc)),
        ( find_executable(Cmd, _) ->
            true
        ; format(user_error, "ERROR: Missing '~w'. Required: ~w~n", [Cmd, Desc]),
          throw(missing_dep)
        ),
        fail
    ; true
    ).

install_npm_deps([]) :- !. % (skip)
install_npm_deps(Deps) :-
    normal_message("installing third-party dependencies via npm", []),
    third_party_path(prefix, ThirdParty), % TODO: add bundle to third_party_path/2
    ExtDir = ~path_concat(ThirdParty, '3rd-npm'),
    mkpath(ExtDir),
    working_directory(Old, ExtDir),
    once_port_reify(install_npm_deps_(Deps), Port),
    cd(Old),
    port_call(Port).

install_npm_deps_(Deps) :-
    ( file_exists('package.json') -> true
    ; process_call(path(npm), [init, '-f'], [stdin(string(""))]) % create if missing
    ),
    process_call(path(npm), [install, '--no-fund', '--save'|Deps], []).

:- export(third_party_custom_ensure/1).
% Like third_party_custom_install/1, but only if some npm dependency
% is missing (so that builds do not need the network once fetched)
third_party_custom_ensure(Bundle) :-
    NodePath = ~third_party_custom_path(node_modules),
    ( obj_invoke(Bundle, bundledef_config, foreign_dep(npm, Dep, _)),
      \+ file_exists(~path_concat(NodePath, ~npm_package_name(Dep))) ->
        third_party_custom_install(Bundle)
    ; true
    ).

% Package name without the version (e.g., 'mathjax@3', '@lezer/highlight')
npm_package_name(Dep, Name) :-
    atom_codes(Dep, Cs),
    ( Cs = [0'@|Cs1] -> Scope = "@" ; Cs1 = Cs, Scope = "" ),
    ( append(Cs2, [0'@|_], Cs1) -> true ; Cs2 = Cs1 ),
    append(Scope, Cs2, NameCs),
    atom_codes(Name, NameCs).

:- export(third_party_custom_path/2).
third_party_custom_path(node_modules, Path) :-
    third_party_path(prefix, ThirdParty), % TODO: add bundle to third_party_path/2?
    Path = ~path_concat(ThirdParty, '3rd-npm/node_modules').
