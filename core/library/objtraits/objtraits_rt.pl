:- module(objtraits_rt, [], [assertions]).

:- doc(title, "Run time of objtraits").

:- doc(module, "Calls on the members of traits of a datum (an atom)
   when the trait or the member is known only at run time.  A member
   is defined by the clauses of a module, compiled as @lib{traits}
   does (see @tt{objtraits_tr}).").

% (the tables of the traits, see objtraits_tr; the modules that declare
% the traits add their entries, objtraits_rt:'$trait_call'(...) :- ...)
:- export('$trait_call'/3).
:- multifile('$trait_call'/3).
:- export('$trait_defined'/3).
:- multifile('$trait_defined'/3).
:- export('$trait_impl'/2).
:- multifile('$trait_impl'/2).
:- export('$trait_alias'/2).
:- multifile('$trait_alias'/2).

% ---------------------------------------------------------------------------
% Aliases

:- use_module(library(lists), [member/2]).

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
   clauses, if @var{Target} defines it (fails otherwise)".

obj_invoke(_Target, _Trait, Head) :- var(Head), !,
    throw(error(uninstantiated, obj_invoke/3)).
obj_invoke(Target, Trait0, Head) :-
    alias_trait(Trait0, Target, Head, Trait),
    ( '$trait_defined'(Head, Trait, Target) -> true ; fail ),
    '$trait_call'(Head, Trait, Target).

:- export(obj_defines/3).
:- pred obj_defines(Target, Trait, Head) # "The datum @var{Target}
   defines @var{Head}, a member of @var{Trait} (a trait, or an alias:
   its trait with @var{Head})".

obj_defines(_Target, _Trait, Head) :- var(Head), !,
    throw(error(uninstantiated, obj_defines/3)).
obj_defines(Target, Trait0, Head) :-
    alias_trait(Trait0, Target, Head, Trait),
    defines_(Target, Trait, Head).

defines_(Target, Trait, Head) :-
    '$trait_defined'(Head, Trait, Target).

:- export(obj_implements/2).
:- pred obj_implements(Target, Trait) # "The datum @var{Target}
   implements @var{Trait}".

obj_implements(Target, Trait) :-
    ( '$trait_impl'(Trait, Target) -> true ; fail ).
