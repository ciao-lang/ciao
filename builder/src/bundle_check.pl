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
     its items;
   @item an optional item (see @lib{item_flags}) has a @tt{comment/1},
     at most one of @tt{optional} and @tt{optional(P)},
     its name has no @tt{__} (each dot of its path is @tt{__} in its
     compilation fact), and it is not needed by a non-optional item
     (unless declared @tt{item_dep(J, [optional])});
   @item an item with @tt{needs_dep(D)} is optional, and @tt{D} is an
     optional dependency of its bundle (in @tt{depends/1});
   @item no two flags of the bundle have the same name (of the hooks,
     of foreign dependencies, of optional items);
   @item there is no cycle of @tt{item_dep/1,2}.
   @end{itemize}").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(objtraits/objtraits_rt), [obj_defines/3]).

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
    \+ valid_bundle_flag_name(K).
bundle_error(B, ['foreign_dep(', K, ') '|Msg]) :-
    (B as bundledef_config).foreign_dep(K, D),
    fdep_error(B, K, D, Msg).
bundle_error(B, ['Invalid ', M, '(', K, ') in the item ', I, ' (flags and foreign dependencies belong to the bundle)']) :-
    bundle_item(B, I),
    ( (I as bundledef_config).flag(K, _), M = flag
    ; (I as bundledef_config).foreign_dep(K, _), M = foreign_dep
    ).
bundle_error(B, ['Duplicated bundle flag name \'', K, '\'']) :-
    findall(K0, bundle_flag_datum(B, K0, _), Ks),
    duplicated(Ks, Ds),
    member(K, Ds).
bundle_error(B, ['The item ', I|Msg]) :-
    bundle_item(B, I),
    item_error(I, Msg).

:- use_module(ciaobld(bundle_configure), [bundle_flag_datum/3]).
:- use_module(ciaobld(manifest_compiler), [split_target/3]).
:- use_module(ciaobld(bundlehooks/item_flags), [bundle_item/2, item_dep_props/3, item_optional/1]).
:- use_module(library(bundle/bundle_info), [bundle_dep/3]).

% Ds: the elements that appear more than once in Ks (in order, once)
duplicated([], []).
duplicated([K|Ks], Ds) :-
    ( member(K1, Ks), K1 == K ->
        Ds = [K|Ds1], remove_all(Ks, K, Ks1)
    ; Ds = Ds1, Ks1 = Ks
    ),
    duplicated(Ks1, Ds1).

remove_all([], _, []).
remove_all([Y|Ys], X, Zs) :-
    ( Y == X -> Zs = Zs1 ; Zs = [Y|Zs1] ),
    remove_all(Ys, X, Zs1).

% ---------------------------------------------------------------------------
% Items

% Msg: an error of the item I, after "The item I"
item_error(I, [' has more than one optional/0,1']) :-
    findall(x, ( (I as bundledef_item).optional ; (I as bundledef_item).optional(_) ), [_,_|_]).
item_error(I, [' is optional but has no comment/1']) :-
    item_optional(I),
    \+ (I as bundledef_item).comment(_).
item_error(I, [' is optional but its name is not a valid flag name (each part of its path must match [a-z][0-9a-z_]*)']) :-
    item_optional(I),
    split_target(I, _, P), \+ valid_item_flag_name(P).
item_error(I, [' is optional and its name has __ (a dot in its compilation fact)']) :-
    item_optional(I),
    split_target(I, _, P), atom_codes(P, Cs), append(_, "__"||_, Cs).
item_error(I, [' needs the optional item ', J, ' (an optional dependency is item_dep(', P, ', [optional]))']) :-
    \+ item_optional(I),
    item_dep_props(I, J, Props), \+ member(optional, Props),
    item_optional(J),
    split_target(J, _, P).
item_error(I, [' has needs_dep(', D, ') but is not optional']) :-
    (I as bundledef_item).needs_dep(D),
    \+ item_optional(I).
item_error(I, [' has needs_dep(', D, ') but ', D, ' is not an optional dependency of ', B]) :-
    (I as bundledef_item).needs_dep(D),
    split_target(I, B, _),
    \+ ( bundle_dep(B, D, Props), member(optional, Props) ).
item_error(I, [' depends on itself (a cycle of item_dep/1,2)']) :-
    item_reaches(I, I, []), !.

% The item I depends on L (directly or not); Seen avoids looping on
% other cycles
item_reaches(I, L, Seen) :-
    item_dep_props(I, J, _), \+ member(J, Seen),
    ( J == L -> true ; item_reaches(J, L, [J|Seen]) ).

% ---------------------------------------------------------------------------
% Flags

valid_bundle_flag_name(Name) :-
    atom(Name),
    atom_codes(Name, Cs),
    Cs = [C|Cs1], alpha(C), ualphanums(Cs1).

% (the flag of an optional item: its path, e.g., a.b)
valid_item_flag_name(P) :-
    atom_codes(P, Cs),
    ( append(Cs0, "."||Cs1, Cs) ->
        atom_codes(P0, Cs0), atom_codes(P1, Cs1),
        valid_bundle_flag_name(P0), valid_item_flag_name(P1)
    ; valid_bundle_flag_name(P)
    ).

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

% D detects the system's copy by P (it defines that member)
detection(D, P) :-
    member(P-M, [config_tool-config_tool(_), pkg_config-pkg_config(_), cmd-cmd(_)]),
    obj_defines(D, foreign_dep, M).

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
