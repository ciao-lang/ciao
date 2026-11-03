:- module(bundletraits_tr, [
    trait_sent/3, trait_decls/3,
    record_trait/3, trait_has_member/3, trait_has_children/3,
    datum_clauses/6, datum_impl_clauses/4, clean_traits/1,
    tr_error/1
], [assertions, datafacts]).

:- doc(title, "Dispatch predicates of the traits of bundles").

:- doc(module, "The traits of bundle definitions (see
   @tt{bundlehooks_defs.pl}) are compiled as @lib{traits} does: the
   member @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum (the full
   target of a bundle or item, e.g., @tt{'core.engine'}), and its
   clauses for a datum @tt{D} call the local predicate
   @tt{'<D as T>.M'/A}.  Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, the multifile
   @tt{'T$defined'(D, M, A)} says which ones, and the multifile
   @tt{'T$impl'(D)} says that @tt{D} implements @tt{T} (also when it
   defines no member).

   @pred{trait_sent/3} translates @tt{:- trait(T, Members)} into the
   declarations of those predicates, for modules that call them (e.g.,
   @tt{manifest_compiler}), and into two indirection tables, so that
   no predicate name is built at run time: for each member @tt{M/A},

@begin{verbatim}
'$trait_call'(M(X1,...,XA), T, D) :- 'T.M'(D, X1,...,XA).
'$trait_defined'(M(_,...,_), T, D) :- 'T$defined'(D, M, A).
@end{verbatim}

   (the head first, for indexing on the member), and for the trait

@begin{verbatim}
'$trait_impl'(T, D) :- 'T$impl'(D).
@end{verbatim}

   For the modules that implement the traits (the hooks modules, see
   @tt{bundlehooks_tr}), it keeps the traits declared in the module
   (@pred{record_trait/3}) and gives the clauses for the definition
   of a member by a datum (@pred{datum_clauses/6}).").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [append/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [module_error/0]).

% (sentence translation)
trait_sent((:- trait(Trait, Members)), Clauses, _Mod) :-
    trait_decls(Trait, Members, Decls),
    impl_pred(Trait, IP),
    Impl =.. [IP, D],
    Tables = [(:- discontiguous('$trait_call'/3)),
              (:- discontiguous('$trait_defined'/3)),
              (:- discontiguous('$trait_impl'/2)),
              ('$trait_impl'(Trait, D) :- Impl)|Tables0],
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
    impl_pred(Trait, IP),
    Decls = [(:- multifile(DP/3)), (:- discontiguous(DP/3)),
             (:- multifile(IP/1)), (:- discontiguous(IP/1))|Decls0],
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

% The predicate of the datums that implement Trait
impl_pred(Trait, IP) :-
    atom_concat(Trait, '$impl', IP).

% ---------------------------------------------------------------------------
% Traits declared in a module, and definitions of their members

% trait_member(Trait, F, A, Mod), trait_children(Trait, ChildTrait,
% Mod): the trait declarations seen in Mod (see bundlehooks_defs.pl)
:- data trait_member/4.
:- data trait_children/3.
% datum_member(Trait, F, A, Datum, Mod): Datum defines the member F/A
% of Trait in Mod (its dispatch clause and defined fact are emitted)
:- data datum_member/5.
% datum_impl(Trait, Datum, Mod): Datum implements Trait in Mod (its
% impl fact is emitted)
:- data datum_impl/3.

% Record the members of the trait Trait declared in Mod
record_trait([], _, _).
record_trait([M|Ms], Trait, Mod) :-
    ( nonvar(M), M = '$children'(ChildTrait) ->
        assertz_fact(trait_children(Trait, ChildTrait, Mod))
    ; member_spec(M, F, A) ->
        assertz_fact(trait_member(Trait, F, A, Mod))
    ; tr_error(['Invalid member ', M, ' of trait ', Trait])
    ),
    record_trait(Ms, Trait, Mod).

% Head is (the head of) a member of Trait in Mod
trait_has_member(Trait, Head, Mod) :-
    callable(Head),
    functor(Head, F, A),
    trait_member(Trait, F, A, Mod).

% The member '$children' of Trait in Mod is a collection of ChildTrait
trait_has_children(Trait, ChildTrait, Mod) :-
    trait_children(Trait, ChildTrait, Mod).

% Clauses for the definition Head :- Body of a member of Trait by
% Datum (a full target), as library(traits) compiles them: its
% implementation clause, and, the first time for the member and
% Datum, the dispatch clause and the defined fact
datum_clauses(Trait, Head, Datum, Body, Clauses, Mod) :-
    functor(Head, F, A),
    Head =.. [_|Args],
    mangle_impl(Datum, Trait, F, NF),
    Impl =.. [NF|Args],
    Clauses0 = [(Impl :- Body)],
    ( datum_member(Trait, F, A, Datum, Mod) ->
        Clauses = Clauses0
    ; assertz_fact(datum_member(Trait, F, A, Datum, Mod)),
      functor(Impl0, NF, A),
      Impl0 =.. [_|Xs],
      mangle_member(Trait, F, NM),
      Dispatch =.. [NM, Datum|Xs],
      defined_pred(Trait, DP),
      Defined =.. [DP, Datum, F, A],
      % (members of the same name, e.g., cmd/1 and cmd/2, give
      % predicates of the same name)
      Clauses = [(:- push_prolog_flag(multi_arity_warnings, off)),
                 (:- discontiguous(NF/A)), Defined, (Dispatch :- Impl0)|Clauses1],
      append(Clauses0, [(:- pop_prolog_flag(multi_arity_warnings))], Clauses1)
    ).

% Clauses for "Datum implements Trait" (once for each Trait and Datum)
datum_impl_clauses(Trait, Datum, Clauses, Mod) :-
    ( datum_impl(Trait, Datum, Mod) ->
        Clauses = []
    ; assertz_fact(datum_impl(Trait, Datum, Mod)),
      impl_pred(Trait, IP),
      Impl =.. [IP, Datum],
      Clauses = [Impl]
    ).

% Forget the traits and definitions of Mod (at its end)
clean_traits(Mod) :-
    retractall_fact(trait_member(_, _, _, Mod)),
    retractall_fact(trait_children(_, _, Mod)),
    retractall_fact(datum_member(_, _, _, _, Mod)),
    retractall_fact(datum_impl(_, _, Mod)).

% An error in the module (it stops its compilation)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
