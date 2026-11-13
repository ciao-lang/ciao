:- module(bundle_check, [validate_bundle/1], [assertions, ciaobld(bundledef_calls)]).

:- doc(title, "Checks of bundle definitions").

:- doc(module, "The rules of a bundle definition that are not syntax,
   checked on its objects as the builder reads them (see
   @lib{bundledef_traits}), when the builder loads the hooks of the
   bundle (see @tt{manifest_compiler:load_manifest_full/1}):

   @begin{itemize}
   @item flag names match @tt{[a-z][0-9a-z_]*} (so that other tools can
     take them);
   @item each block @tt{foreign_dep(K) @{ ... @}} has at most one
     detection (@tt{config_tool/1}, @tt{pkg_config/1}, @tt{cmd/1});
     @tt{package/1} clauses if and only if @tt{build_system(M)} names
     a package manager; @tt{depends(Ls)} names other blocks of the
     bundle, with no cycle; and an @tt{indirect} block is named by
     some @tt{depends/1};
   @item flags and foreign dependencies belong to the bundle, not to
     its items.
   @end{itemize}").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(ciaobld(bundlehooks/foreign_dep_flags), [dep_flag/3]).

:- pred validate_bundle(Bundle) # "Report each error of the definition
   of @var{Bundle}; throw @tt{error_msg/2} if there is any.".

validate_bundle(Bundle) :-
    findall(Msg, bundle_error(Bundle, Msg), Msgs),
    ( Msgs = [] -> true
    ; ( member(Msg, Msgs),
          append(Msg, [' at \'', Bundle, '\''], Msg1),
          message(error, Msg1),
        fail
      ; true
      ),
      throw(error_msg("invalid definition of bundle `~w'", [Bundle]))
    ).

% Msg: an error of the definition of B (without where, see
% validate_bundle/1)
bundle_error(B, ['Invalid bundle flag name \'', ~~(K), '\' (it must match [a-z][0-9a-z_]*)']) :-
    (B as bundledef_config).flag(K, _),
    \+ fdep_flag_name(B, K), % (named after the block, see foreign_dep_flags)
    \+ valid_bundle_flag_name(K).
bundle_error(B, ['foreign_dep(', K, ') '|Msg]) :-
    (B as bundledef_config).foreign_dep(K, D),
    fdep_error(B, K, D, Msg).
bundle_error(B, ['Invalid ', M, '(', K, ') in the item ', I, ' (flags and foreign dependencies belong to the bundle)']) :-
    bundle_item(B, I),
    ( (I as bundledef_config).flag(K, _), M = flag
    ; (I as bundledef_config).foreign_dep(K, _), M = foreign_dep
    ).

% I: an item of B, at any depth
bundle_item(B, I) :-
    (B as bundledef_item).'$children'(_, I0),
    ( I = I0 ; bundle_item(I0, I) ).

% ---------------------------------------------------------------------------
% Flags

% K is the flag L.origin or L.path of a block foreign_dep(L) of B
fdep_flag_name(B, K) :-
    (B as bundledef_config).foreign_dep(L, _),
    dep_flag(_, L, K), !.

valid_bundle_flag_name(Name) :-
    atom(Name),
    atom_codes(Name, Cs),
    Cs = [C|Cs1], alpha(C), ualphanums(Cs1).

ualphanums([]).
ualphanums([C|Cs]) :- ualphanum(C), ualphanums(Cs).

alpha(C) :- C >= 0'a, C =< 0'z.

ualphanum(0'_) :- !.
ualphanum(C) :- alpha(C), !.
ualphanum(C) :- C >= 0'0, C =< 0'9.

% ---------------------------------------------------------------------------
% Foreign dependencies

% Msg: an error of the block foreign_dep(K) of B (object D), after
% "foreign_dep(K) "
fdep_error(_, _, D, ['has more than one detection (', ~~(Ps), ')']) :-
    findall(P, detection(D, P), Ps), Ps = [_,_|_].
fdep_error(_, _, D, ['has package/1 clauses but no build_system(M) of a package manager (e.g., npm)']) :-
    (D as foreign_dep).package(_), \+ package_manager(D, _).
fdep_error(_, _, D, ['has build_system(', M, ') but no package/1 clauses']) :-
    package_manager(D, M), \+ (D as foreign_dep).package(_).
fdep_error(_, _, D, ['has an invalid depends(', ~~(Ds), ') (a list of names of blocks foreign_dep(L))']) :-
    (D as foreign_dep).depends(Ds), \+ atoms(Ds).
fdep_error(B, _, D, ['depends on \'', L, '\', which is not a block foreign_dep(', L, ')']) :-
    fdep_depends(D, L), \+ (B as bundledef_config).foreign_dep(L, _).
fdep_error(B, K, _, ['depends on itself (a cycle of depends/1)']) :-
    fdep_reaches(B, K, K, []), !.
fdep_error(B, K, D, ['is indirect but no block depends on it']) :-
    (D as foreign_dep).indirect,
    \+ ( (B as bundledef_config).foreign_dep(_, D2), fdep_depends(D2, K) ).

% D detects the system's copy by P (each kind once)
detection(D, config_tool) :- \+ \+ (D as foreign_dep).config_tool(_).
detection(D, pkg_config) :- \+ \+ (D as foreign_dep).pkg_config(_).
detection(D, cmd) :- \+ \+ (D as foreign_dep).cmd(_).

% M: the package manager of the build system of D (none for the build
% systems that are not one)
package_manager(D, M) :-
    (D as foreign_dep).build_system(M), atom(M),
    \+ member(M, [gnu_build_system, prebuilt, custom]), !.

% D depends on the block L (by a valid depends/1)
fdep_depends(D, L) :-
    (D as foreign_dep).depends(Ls), atoms(Ls),
    member(L, Ls).

% The block K of B depends on L (directly or not); Seen avoids looping
% on other cycles
fdep_reaches(B, K, L, Seen) :-
    (B as bundledef_config).foreign_dep(K, D),
    fdep_depends(D, K1), \+ member(K1, Seen),
    ( K1 == L -> true ; fdep_reaches(B, K1, L, [K1|Seen]) ).

atoms(Xs) :- nonvar(Xs), Xs = [], !.
atoms(Xs) :- nonvar(Xs), Xs = [X|Xs1], atom(X), atoms(Xs1).
