:- module(bundle_group, [], [assertions, fsyntax, ciaobld(bundledef_calls)]).

:- doc(title, "Groups of a host bundle and its fragments").

:- doc(module, "An @em{extension} of a bundle @var{H} (its @em{host})
   declares the dependency @tt{H-[host]}.  A @em{fragment} is an
   extension that must be available when its host is compiled (the
   compiled code of the host depends on its presence and configuration):
   the host lists it as @tt{X-[optional, fragment]}.  A host and its
   present fragments form a group, configured and built together.
   Other extensions (not listed by their host) are loaded by the host
   when present; for the builder they are ordinary dependencies.").

:- use_module(library(lists), [member/2]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(internals), ['$bundle_id'/1, '$bundle_id_off'/1]).
:- use_module(library(bundle/bundle_info), [bundle_dep/3]).
:- use_module(ciaobld(manifest_compiler), [ensure_load_manifest/1]).
:- use_module(library(objtraits/objtraits_rt),
    [obj_defines/3]).

:- export(bundle_host/2).
% Host is the host of the fragment Bundle (both present)
bundle_host(Bundle, Host) :-
    declared_host(Bundle, Host),
    '$bundle_id'(Host),
    lists_fragment(Host, Bundle),
    !.

:- export(declared_host/2).
% Bundle declares Host as its host (Host may be missing)
declared_host(Bundle, Host) :-
    bundle_dep(Bundle, Host, Props),
    member(host, Props),
    !.

lists_fragment(Host, Bundle) :-
    bundle_dep(Host, Bundle, Props),
    member(fragment, Props),
    !.

:- export(host_fragments/2).
% Fragments: the present fragments of Host
host_fragments(Host) := Fragments :-
    Fragments = ~findall(X, ( bundle_dep(Host, X, Props),
                              member(fragment, Props),
                              '$bundle_id'(X) )).

:- export(bundle_group/2).
% Members: the group of Bundle (its host and the present fragments of
% that host), or just [Bundle]
bundle_group(Bundle) := Members :-
    ( bundle_host(Bundle, Host) -> true ; Host = Bundle ),
    Members = [Host| ~host_fragments(Host)].

:- export(check_fragment_decls/1).
% Each present fragment of Host declares Host as its host (throws an
% error otherwise)
check_fragment_decls(Host) :-
    ( member(X, ~host_fragments(Host)),
      \+ declared_host(X, Host) ->
        throw(error_msg("bundle `~w' is a fragment of `~w', but it does not declare `~w-[host]' in its dependencies", [X, Host, Host]))
    ; true
    ).

% ---------------------------------------------------------------------------
% Active optional dependencies (they need the configuration of the
% bundle and of its dependencies)

:- export(optional_deps/2).
% Deps: the optional dependencies of Bundle, present or not (in the
% order of its depends/1)
optional_deps(Bundle) := ~findall(D, ( bundle_dep(Bundle, D, Props),
                                      member(optional, Props) )).

:- export(active_optional_deps/2).
% Deps: the active optional dependencies of Bundle (see
% active_optional_dep/2)
active_optional_deps(Bundle) := ~findall(D, active_optional_dep(Bundle, D)).

:- export(active_optional_dep/2).
% D is an optional dependency of Bundle that is present, enabled (if it
% has an `enabled' flag), and accepted by the hook optional_dep_active/1
% of Bundle (if it has one; e.g., to use none in a reduced version)
active_optional_dep(Bundle, D) :-
    bundle_dep(Bundle, D, Props),
    member(optional, Props),
    '$bundle_id'(D),
    ensure_load_manifest(Bundle), % (for optional_dep_active/1)
    bundle_enabled(D),
    ( obj_defines(Bundle, bundledef_config, optional_dep_active(_)) ->
        ( (Bundle as bundledef_config).optional_dep_active(D) -> true ; fail )
    ; true
    ).

:- export(bundle_enabled/1).
% Bundle is not disabled (no B.bundlereg-off, see
% internals:reload_bundleregs_off/0)
bundle_enabled(Bundle) :-
    \+ '$bundle_id_off'(Bundle).

:- export(active_fragments/2).
% Fragments: the fragments of Host that are present and, if optional,
% active
active_fragments(Host) := ~findall(X, ( member(X, ~host_fragments(Host)),
                                        fragment_active(Host, X) )).

fragment_active(Host, X) :-
    bundle_dep(Host, X, Props),
    !,
    ( member(optional, Props) -> active_optional_dep(Host, X) ; true ).
