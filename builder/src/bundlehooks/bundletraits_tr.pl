:- module(bundletraits_tr, [trait_sent/3, trait_decls/3, mangle_member/3, mangle_impl/4, defined_pred/2], [assertions]).

:- doc(title, "Dispatch predicates of the traits of bundles").

:- doc(module, "The traits of bundle definitions (see
   @tt{bundlehooks_defs.pl}) are compiled as @lib{traits} does: the
   member @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum (the full
   target of a bundle or item, e.g., @tt{'core.engine'}), and its
   clauses for a datum @tt{D} call the local predicate
   @tt{'<D as T>.M'/A}.  Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, and the multifile
   @tt{'T$defined'(D, M, A)} says which ones.

   @pred{trait_sent/3} translates @tt{:- trait(T, Members)} into the
   declarations of those predicates, for modules that call them (e.g.,
   @tt{manifest_compiler}), and into two indirection tables, so that
   no predicate name is built at run time: for each member @tt{M/A},

@begin{verbatim}
'$trait_call'(M(X1,...,XA), T, D) :- 'T.M'(D, X1,...,XA).
'$trait_defined'(M(_,...,_), T, D) :- 'T$defined'(D, M, A).
@end{verbatim}

   (the head first, for indexing on the member).").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [append/3]).

% (sentence translation)
trait_sent((:- trait(Trait, Members)), Clauses, _Mod) :-
    trait_decls(Trait, Members, Decls),
    Tables = [(:- discontiguous('$trait_call'/3)),
              (:- discontiguous('$trait_defined'/3))|Tables0],
    member_tables(Members, Trait, Tables0),
    append(Decls, Tables, Clauses).

% Clauses of '$trait_call'/3 and '$trait_defined'/3 for Members
member_tables([], _, []).
member_tables([M|Ms], Trait, Clauses) :-
    ( member_spec(M, F, A) ->
        functor(Head, F, A),
        Head =.. [_|Xs],
        mangle_member(Trait, F, NF),
        Dispatch =.. [NF, D|Xs],
        defined_pred(Trait, DP),
        Defined =.. [DP, D, F, A],
        functor(Head0, F, A),
        Clauses = [('$trait_call'(Head, Trait, D) :- Dispatch),
                   ('$trait_defined'(Head0, Trait, D) :- Defined)|Clauses0]
    ; Clauses = Clauses0
    ),
    member_tables(Ms, Trait, Clauses0).

% Decls for the dispatch predicates of the trait Trait, whose members
% are Members (F/A, or '$children'(T) for the member '$children'/2)
trait_decls(Trait, Members, Decls) :-
    defined_pred(Trait, DP),
    Decls = [(:- multifile(DP/3)), (:- discontiguous(DP/3))|Decls0],
    member_decls(Members, Trait, Decls0).

member_decls([], _, []).
member_decls([M|Ms], Trait, Decls) :-
    ( member_spec(M, F, A) ->
        A1 is A + 1,
        mangle_member(Trait, F, NF),
        Decls = [(:- multifile(NF/A1)), (:- discontiguous(NF/A1))|Decls0]
    ; Decls = Decls0
    ),
    member_decls(Ms, Trait, Decls0).

member_spec(M, F, A) :- nonvar(M), M = F/A, atom(F), integer(A), !.
member_spec(M, '$children', 2) :- nonvar(M), M = '$children'(_).

% The dispatch predicate of the member F of Trait
mangle_member(Trait, F, NF) :-
    atom_concat([Trait, '.', F], NF).

% The implementation of the member F of Trait by the datum Self
mangle_impl(Self, Trait, F, NF) :-
    atom_concat(['<', Self, ' as ', Trait, '>', '.', F], NF).

% The predicate of the members defined for each datum of Trait
defined_pred(Trait, DP) :-
    atom_concat(Trait, '$defined', DP).
