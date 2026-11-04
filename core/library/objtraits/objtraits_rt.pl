:- module(objtraits_rt, [], [assertions, datafacts]).

:- doc(title, "Run time of objtraits").

:- doc(module, "Calls on the members of traits of a datum (an atom)
   when the trait or the member is known only at run time.  A member
   is defined either by a clause of a module (compiled as @lib{traits}
   does, see @tt{objtraits_tr}) or by a fact stored at run time
   (@pred{obj_fact/3} and @pred{obj_impl/2}, e.g., by a reader of data
   files), the dynamic counterpart of those clauses.").

% (the tables of the traits, see objtraits_tr; their entries come from
% the modules that declare the traits)
:- multifile('$trait_call'/3).
:- multifile('$trait_defined'/3).
:- multifile('$trait_impl'/2).
:- multifile('$trait_alias'/2).
:- multifile('$trait_shallow_member'/2).

% ---------------------------------------------------------------------------
% Facts stored at run time

:- export(obj_fact/3).
% obj_fact(Target, Trait, Head): Head, a member of Trait, holds for the
% datum Target (the counterpart of 'Trait.M'(Target, ...))
:- data obj_fact/3.

:- export(obj_impl/2).
% obj_impl(Target, Trait): the datum Target implements Trait (the
% counterpart of 'Trait$impl'(Target))
:- data obj_impl/2.

:- export(add_obj_fact/3).
add_obj_fact(Target, Trait, Head) :-
    assertz_fact(obj_fact(Target, Trait, Head)).

:- export(add_obj_impl/2).
add_obj_impl(Target, Trait) :-
    assertz_fact(obj_impl(Target, Trait)).

:- export(del_obj_facts/1).
% Remove the facts of Target
del_obj_facts(Target) :-
    retractall_fact(obj_fact(Target, _, _)),
    retractall_fact(obj_impl(Target, _)).

% ---------------------------------------------------------------------------
% Aliases

:- use_module(library(lists), [member/2]).

:- export(obj_trait_alias/2).
% The traits Traits of the alias Alias (see objtraits_tr; for readers
% of data, e.g., to store the impl facts of a datum)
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
   of the datum @var{Target} (as @tt{(Target as Trait).Head}): its
   clauses (if @var{Target} defines it in a module), then its facts
   stored at run time".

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
:- pred obj_defines(Target, Trait, Head) # "The datum @var{Target}
   defines @var{Head}, a member of @var{Trait} (a trait, or an alias:
   its trait with @var{Head}), in a module or by facts stored at run
   time".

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
:- pred obj_implements(Target, Trait) # "The datum @var{Target}
   implements @var{Trait} (declared in a module, or by a fact stored
   at run time)".

obj_implements(Target, Trait) :-
    ( '$trait_impl'(Trait, Target) -> true
    ; obj_impl(Target, Trait) -> true
    ).
