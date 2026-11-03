:- module(bundleobj_rt, [], [assertions, datafacts]).

:- doc(title, "Runtime of bundle objects").

:- doc(module, "Calls on the objects of bundle definitions (a bundle,
   its items, its flags), as members of their traits (see
   @tt{bundlehooks_defs.pl}).  A member is defined either by a clause
   of the hooks module of the bundle (compiled as @lib{traits} does,
   see @tt{bundletraits_tr}) or by a fact of its @tt{Manifest.pl}
   (read by @tt{manifest_compiler}, stored here as the dynamic
   counterpart of those clauses: @pred{obj_fact/3} and
   @pred{obj_impl/2}).").

% (the dispatch predicates of the traits and their tables, see
% bundletraits_tr)
:- load_compilation_module(ciaobld(bundlehooks/bundletraits_tr)).
:- add_sentence_trans(bundletraits_tr:trait_sent/3, 320).
:- include(ciaobld(bundlehooks/bundlehooks_defs)).

% ---------------------------------------------------------------------------
% Facts of Manifest.pl

:- export(obj_fact/3).
% obj_fact(Target, Trait, Head): Head, a member of Trait, holds for the
% object Target (the bundle or one of its items, e.g., 'core.engine')
% in Manifest.pl (the counterpart of 'Trait.M'(Target, ...))
:- data obj_fact/3.

:- export(obj_impl/2).
% obj_impl(Target, Trait): the object Target implements Trait in
% Manifest.pl (the counterpart of 'Trait$impl'(Target))
:- data obj_impl/2.

:- export(add_obj_fact/3).
add_obj_fact(Target, Trait, Head) :-
    assertz_fact(obj_fact(Target, Trait, Head)).

:- export(add_obj_impl/2).
add_obj_impl(Target, Trait) :-
    assertz_fact(obj_impl(Target, Trait)).

:- export(del_obj_facts/1).
% Remove the facts of Target (not of its nested objects)
del_obj_facts(Target) :-
    retractall_fact(obj_fact(Target, _, _)),
    retractall_fact(obj_impl(Target, _)).

% ---------------------------------------------------------------------------
% Aliases

:- use_module(library(lists), [member/2]).

:- export(obj_trait_alias/2).
% The traits Traits of the alias Alias (see bundletraits_tr; for
% readers of data, e.g., the impl facts of Manifest.pl)
obj_trait_alias(Alias, Traits) :-
    '$trait_alias'(Alias, Traits).

% Trait is Trait0, or the trait of the alias Trait0 that Target
% defines Head for (unique: no member is in two traits of an alias);
% fails for an alias if Target does not define Head
alias_trait(Trait0, Target, Head, Trait) :-
    ( atom(Trait0), '$trait_alias'(Trait0, Traits) ->
        member(Trait, Traits),
        defines_(Target, Trait, Head),
        !
    ; Trait = Trait0
    ).

% ---------------------------------------------------------------------------
% Calls

:- export(obj_invoke/3).
:- pred obj_invoke(Target, Trait, Head) # "Invoke the member @var{Head}
   of @var{Trait} (a trait, or an alias: its trait with @var{Head})
   of the object @var{Target} (as @tt{(Target as Trait).Head}): its
   clauses in the hooks (if @var{Target} defines it there), then its
   facts in @tt{Manifest.pl}".

obj_invoke(_Target, _Trait, Head) :- var(Head), !,
    throw(error(uninstantiated, obj_invoke/3)).
obj_invoke(Target, Trait0, Head) :-
    alias_trait(Trait0, Target, Head, Trait),
    ( % (nondet)
      ( '$trait_defined'(Head, Trait, Target) -> true ; fail ),
      '$trait_call'(Head, Trait, Target)
    ; obj_fact(Target, Trait, Head)
    ).

:- export(obj_defines/3).
:- pred obj_defines(Target, Trait, Head) # "The object @var{Target}
   defines @var{Head}, a member of @var{Trait} (a trait, or an alias:
   its trait with @var{Head}), in the hooks or in @tt{Manifest.pl}".

obj_defines(_Target, _Trait, Head) :- var(Head), !,
    throw(error(uninstantiated, obj_defines/3)).
obj_defines(Target, Trait0, Head) :-
    alias_trait(Trait0, Target, Head, Trait),
    defines_(Target, Trait, Head).

defines_(Target, Trait, Head) :-
    ( '$trait_defined'(Head, Trait, Target)
    ; functor(Head, F, A),
      functor(Head0, F, A),
      ( obj_fact(Target, Trait, Head0) -> true ; fail )
    ).

:- export(obj_implements/2).
:- pred obj_implements(Target, Trait) # "The object @var{Target}
   implements @var{Trait} (declared in the hooks, or a bundle or item
   of @tt{Manifest.pl})".

obj_implements(Target, Trait) :-
    ( '$trait_impl'(Trait, Target) -> true
    ; obj_impl(Target, Trait) -> true
    ).
