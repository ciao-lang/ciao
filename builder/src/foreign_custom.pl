:- module(foreign_custom, [], [assertions, basicmodes, fsyntax, hiord]).

:- doc(title, "Package managers for foreign dependencies").
:- doc(author, "The Ciao Development Team").

:- doc(module, "A block @tt{foreign_dep(L) @{ ... @}} with
   @tt{build_system(M)}, for a package manager @tt{M} known here
   (@tt{npm}), is a set of packages (@tt{package(Name)} facts),
   installed by @tt{M} into a directory of @tt{third-party/} shared by
   all bundles.  For each manager: the command that it needs, how a
   package is seen as installed (without running the manager), and how
   packages are installed and uninstalled.").

:- use_module(library(lists), [append/3]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(system), [file_exists/1, working_directory/2, cd/1]).
:- use_module(library(process), [process_call/3]).
:- use_module(library(port_reify)).
:- use_module(ciaobld(foreign_install), [third_party_path/2]).

:- export(package_manager/2).
% M is a package manager, which needs the command Cmd
package_manager(npm, npm).

:- export(package_installed/2).
% The package Pkg of the manager M is installed
package_installed(npm, Pkg) :-
    file_exists(~path_concat(~foreign_custom_path(node_modules), ~npm_package_name(Pkg))).

:- export(packages_install/2).
% Install the packages Pkgs with the manager M
packages_install(npm, Pkgs) :-
    normal_message("installing ~w via npm", [Pkgs]),
    in_npm_dir(npm_install(Pkgs)).

:- export(packages_uninstall/2).
% Uninstall the packages Pkgs of the manager M
packages_uninstall(npm, Pkgs) :-
    normal_message("uninstalling ~w via npm", [Pkgs]),
    in_npm_dir(npm_uninstall(Pkgs)).

% (npm) the packages are in third-party/3rd-npm (its package.json)
:- meta_predicate in_npm_dir(goal).
in_npm_dir(G) :-
    third_party_path(prefix, ThirdParty),
    Dir = ~path_concat(ThirdParty, '3rd-npm'),
    mkpath(Dir),
    working_directory(Old, Dir),
    once_port_reify(G, Port),
    cd(Old),
    port_call(Port).

npm_install(Pkgs) :-
    ( file_exists('package.json') -> true
    ; process_call(path(npm), [init, '-f'], [stdin(string(""))]) % create if missing
    ),
    process_call(path(npm), [install, '--no-fund', '--save'|Pkgs], [status(0)]).

npm_uninstall(Pkgs) :-
    ( file_exists('package.json') ->
        process_call(path(npm), [uninstall, '--save'|~names(Pkgs)], [status(0)])
    ; true
    ).

names([], []).
names([P|Ps], [N|Ns]) :- npm_package_name(P, N), names(Ps, Ns).

% Package name without the version (e.g., 'mathjax@3', '@lezer/highlight')
npm_package_name(Dep, Name) :-
    atom_codes(Dep, Cs),
    ( Cs = [0'@|Cs1] -> Scope = "@" ; Cs1 = Cs, Scope = "" ),
    ( append(Cs2, [0'@|_], Cs1) -> true ; Cs2 = Cs1 ),
    append(Scope, Cs2, NameCs),
    atom_codes(Name, NameCs).

:- export(foreign_custom_path/2).
foreign_custom_path(node_modules, Path) :-
    third_party_path(prefix, ThirdParty), % TODO: add bundle to third_party_path/2?
    Path = ~path_concat(ThirdParty, '3rd-npm/node_modules').
