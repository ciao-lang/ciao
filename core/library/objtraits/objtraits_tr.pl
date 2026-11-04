:- module(objtraits_tr, [
    trait_sent/3, trait_decls/3,
    record_trait/3, trait_has_member/3, trait_member_spec/4,
    record_member_decl/2, check_required/1,
    record_alias/3, resolve_member/4, record_module_impl/2, module_impl/2,
    datum_clauses/6, datum_impl_clauses/4, tas_impl_clauses/4,
    datum_implements/3, clean_traits/1,
    tr_error/1
], [assertions, datafacts]).

:- doc(title, "Translation for objtraits").

:- doc(module, "Traits are compiled as @lib{traits} does: the member
   @tt{M/A} of the trait @tt{T} is the multifile predicate
   @tt{'T.M'/(A+1)}, whose first argument is the datum (an atom), and
   its clauses for a datum @tt{D} call the local predicate
   @tt{'<D as T>.M'/A}.  Unlike @lib{traits}, a dispatch clause exists
   only for the members that @tt{D} defines, the multifile
   @tt{'T$defined'(D, M, A)} says which ones, and the multifile
   @tt{'T$impl'(D)} says that @tt{D} implements @tt{T} (also when it
   defines no member).

   @pred{trait_sent/3} translates @tt{:- trait(T, Members)} into the
   declarations of those predicates, for modules that call them, and
   into two indirection tables, so that no predicate name is built at
   run time (multifile, so that several modules contribute the
   entries of their traits): for each member @tt{M/A},

@begin{verbatim}
'$trait_call'(M(X1,...,XA), T, D) :- 'T.M'(D, X1,...,XA).
'$trait_defined'(M(_,...,_), T, D) :- 'T$defined'(D, M, A).
@end{verbatim}

   (the head first, for indexing on the member), and for the trait

@begin{verbatim}
'$trait_impl'(T, D) :- 'T$impl'(D).
@end{verbatim}

   @tt{:- trait_alias(A, [T1, ..., Tn])} names a group of traits,
   without an identity of its own (as a trait alias in Rust): a datum
   implements A if it implements each @tt{Ti}, and a member of A is
   the member of the unique @tt{Ti} that has it (no member is in two
   of them).  An alias is compile-time only; at run time it is only
   the multifile fact @tt{'$trait_alias'(A, [T1, ..., Tn])}, for
   readers of data.

   A member is required (every datum that implements the trait in a
   module defines it, see @pred{check_required/1}) unless declared
   otherwise, per member (@tt{T.F/N}) or per trait (@tt{T}):
   @tt{:- allow_shallow(Spec)} (the member may have facts in the
   shallow part of a datum, stored at run time; a datum may have none;
   the multifile table @tt{'$trait_shallow_member'(Head, T)}), and
   @tt{:- allow_undefined(Spec)} (a datum may leave the member
   undefined, and calls fail; per trait, every member that is not
   shallow).

   For the modules that implement the traits, it keeps the traits and
   aliases declared in the module (@pred{record_trait/3},
   @pred{record_alias/3}), the traits of the module's object
   (@tt{:- impl(T)}, @pred{record_module_impl/2}), and gives the
   clauses for the definition of a member by a datum
   (@pred{datum_clauses/6}) and for a datum implementing a trait
   (@pred{datum_impl_clauses/4}).").

:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(library(compiler/c_itf), [module_error/0]).

% (sentence translation)
trait_sent(0, _, Mod) :- !,
    clean_traits(Mod),
    fail.
trait_sent(end_of_file, Clauses, Mod) :- !,
    check_required(Mod),
    clean_traits(Mod),
    Clauses = [end_of_file].
trait_sent((:- trait(Trait, Members)), Clauses, Mod) :- !,
    record_trait(Members, Trait, Mod),
    trait_decls(Trait, Members, Decls),
    impl_pred(Trait, IP),
    Impl =.. [IP, D],
    % (multifile: several modules contribute the entries of their traits)
    Tables = [(:- multifile('$trait_call'/3)), (:- discontiguous('$trait_call'/3)),
              (:- multifile('$trait_defined'/3)), (:- discontiguous('$trait_defined'/3)),
              (:- multifile('$trait_impl'/2)), (:- discontiguous('$trait_impl'/2)),
              ('$trait_impl'(Trait, D) :- Impl)|Tables0],
    member_tables(Members, Trait, Tables0),
    append(Decls, Tables, Clauses).
trait_sent((:- trait_alias(Alias, Traits)), Clauses, Mod) :- !,
    record_alias(Alias, Traits, Mod),
    Clauses = [(:- multifile('$trait_alias'/2)), (:- discontiguous('$trait_alias'/2)),
               '$trait_alias'(Alias, Traits)].
trait_sent((:- Decl), Clauses, Mod) :-
    member_decl(Decl), !,
    ( record_member_decl(Decl, Mod), Decl = allow_shallow(Spec) ->
        spec_members(Spec, Trait, FAs, Mod),
        shallow_table(FAs, Trait, Facts),
        Clauses = [(:- multifile('$trait_shallow_member'/2)),
                   (:- discontiguous('$trait_shallow_member'/2))|Facts]
    ; Clauses = []
    ).

% Facts '$trait_shallow_member'(Head, Trait) for the members FAs
shallow_table([], _, []).
shallow_table([F/A|FAs], Trait, ['$trait_shallow_member'(Head, Trait)|Facts]) :-
    functor(Head, F, A),
    shallow_table(FAs, Trait, Facts).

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
% are Members (F/A)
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

member_spec(M, F, A) :- nonvar(M), M = F/A, atom(F), integer(A).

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

% trait_def(Trait, Mod), trait_member(Trait, F, A, Mod): the trait
% declarations seen in Mod
:- data trait_def/2.
:- data trait_member/4.
% trait_shallow(Trait, F, A, Mod), trait_undef(Trait, F, A, Mod): the
% member F/A of Trait is declared shallow or allowed undefined (per
% member); shallow_all(Trait, Mod), undef_all(Trait, Mod): the same per
% trait
:- data trait_shallow/4.
:- data trait_undef/4.
:- data shallow_all/2.
:- data undef_all/2.
% datum_member(Trait, F, A, Datum, Mod): Datum defines the member F/A
% of Trait in Mod (its dispatch clause and defined fact are emitted)
:- data datum_member/5.
% datum_impl(Trait, Datum, Mod): Datum implements Trait in Mod (its
% impl fact is emitted)
:- data datum_impl/3.
% trait_alias(Alias, Traits, Mod): the alias declared in Mod
:- data trait_alias/3.
% module_impl(Trait, Mod): the module's object implements Trait
% (:- impl(Trait) in Mod)
:- data module_impl/2.

% Record the members of the trait Trait declared in Mod
record_trait(Ms, Trait, Mod) :-
    ( trait_def(Trait, Mod) -> true
    ; assertz_fact(trait_def(Trait, Mod))
    ),
    record_members(Ms, Trait, Mod).

record_members([], _, _).
record_members([M|Ms], Trait, Mod) :-
    ( member_spec(M, F, A) ->
        assertz_fact(trait_member(Trait, F, A, Mod))
    ; tr_error(['Invalid member ', M, ' of trait ', Trait])
    ),
    record_members(Ms, Trait, Mod).

% Declarations about members (:- Decl)
member_decl(allow_shallow(_)).
member_decl(allow_undefined(_)).

% Record :- allow_shallow(Spec) or :- allow_undefined(Spec) in Mod
% (Spec: T or T.F/N; T declared before); fails after an error
record_member_decl(Decl, Mod) :-
    Decl =.. [D, Spec],
    ( spec_members(Spec, Trait, FAs, Mod) -> true
    ; ( nonvar(Spec), Spec = '\6\dot'(T, F)/A -> Shown = [T, '.', F, '/', A]
      ; Shown = [~~(Spec)]
      ),
      append(['Invalid :- ', D, '('|Shown], [') (a trait or a member T.F/N declared before)'], Msg),
      tr_error(Msg),
      fail
    ),
    record_member_decl_(D, Spec, Trait, FAs, Mod).

record_member_decl_(allow_shallow, Spec, Trait, FAs, Mod) :-
    ( member(F/A, FAs), trait_undef(Trait, F, A, Mod) ->
        tr_error(['Member ', Trait, '.', F, '/', A, ' both allow_shallow and allow_undefined']),
        fail
    ; atom(Spec) ->
        set_once(shallow_all(Trait, Mod))
    ; FAs = [F/A],
      set_once(trait_shallow(Trait, F, A, Mod))
    ).
record_member_decl_(allow_undefined, Spec, Trait, FAs, Mod) :-
    ( atom(Spec) ->
        set_once(undef_all(Trait, Mod))
    ; FAs = [F/A],
      ( shallow_member(Trait, F, A, Mod) ->
          tr_error(['Member ', Trait, '.', F, '/', A, ' both allow_shallow and allow_undefined (shallow members may be undefined)']),
          fail
      ; set_once(trait_undef(Trait, F, A, Mod))
      )
    ).

set_once(Fact) :-
    ( current_fact(Fact) -> true ; assertz_fact(Fact) ).

% The members FAs of the trait Trait named by Spec (T: all; T.F/N: F/N)
spec_members(Spec, Trait, FAs, Mod) :-
    ( atom(Spec) ->
        Trait = Spec,
        trait_def(Trait, Mod),
        findall(F/A, trait_member(Trait, F, A, Mod), FAs)
    ; nonvar(Spec), Spec = '\6\dot'(Trait, F)/A,
      atom(Trait), atom(F), integer(A),
      trait_member(Trait, F, A, Mod),
      FAs = [F/A]
    ).

% F/A of Trait is shallow in Mod
shallow_member(Trait, F, A, Mod) :-
    ( trait_shallow(Trait, F, A, Mod) -> true
    ; shallow_all(Trait, Mod)
    ).

% F/A of Trait is required in Mod
required_member(Trait, F, A, Mod) :-
    trait_member(Trait, F, A, Mod),
    \+ shallow_member(Trait, F, A, Mod),
    \+ trait_undef(Trait, F, A, Mod),
    \+ undef_all(Trait, Mod).

% Errors for the required members not defined by the datums that
% implement their traits in Mod (at its end)
check_required(Mod) :-
    ( datum_impl(Trait, Datum, Mod),
      required_member(Trait, F, A, Mod),
      \+ datum_member(Trait, F, A, Datum, Mod),
      tr_error([Datum, ' implements ', Trait, ' but does not define the required member ', F, '/', A]),
      fail
    ; true
    ).

% Record the alias Alias of the traits Traits (declared before, with
% no member in two of them) declared in Mod
record_alias(Alias, Traits, Mod) :-
    ( member(T, Traits), \+ trait_def(T, Mod) ->
        tr_error(['Unknown trait ', T, ' in the alias ', Alias])
    ; member(T1, Traits), member(T2, Traits), T1 @< T2,
      trait_member(T1, F, A, Mod), trait_member(T2, F, A, Mod) ->
        tr_error(['Member ', F, '/', A, ' in the traits ', T1, ' and ', T2, ' of the alias ', Alias])
    ; assertz_fact(trait_alias(Alias, Traits, Mod))
    ).

% :- impl(Trait) in Mod: the module's object implements Trait (Trait
% declared before); fails after an error
record_module_impl(Trait, Mod) :-
    ( \+ atom(Trait) ; \+ trait_def(Trait, Mod) ),
    !,
    tr_error(['Unknown trait ', Trait, ' in :- impl(', Trait, ')']),
    fail.
record_module_impl(Trait, Mod) :-
    ( module_impl(Trait, Mod) -> true
    ; assertz_fact(module_impl(Trait, Mod))
    ).

% The traits of TA, an alias or a trait, in Mod
alias_traits(TA, Traits, Mod) :-
    ( trait_alias(TA, Traits0, Mod) -> Traits = Traits0
    ; Traits = [TA]
    ).

% Trait is the trait of TA (an alias or a trait) that has the member
% Head in Mod (unique, see record_alias/3)
resolve_member(TA, Head, Trait, Mod) :-
    alias_traits(TA, Traits, Mod),
    member(Trait, Traits),
    trait_has_member(Trait, Head, Mod),
    !.

% Head is (the head of) a member of Trait in Mod
trait_has_member(Trait, Head, Mod) :-
    callable(Head),
    functor(Head, F, A),
    trait_member(Trait, F, A, Mod).

% F/A is a member of Trait in Mod
trait_member_spec(Trait, F, A, Mod) :-
    trait_member(Trait, F, A, Mod).

% Datum implements Trait in Mod (its impl fact was emitted)
datum_implements(Trait, Datum, Mod) :-
    datum_impl(Trait, Datum, Mod).

% Clauses for the definition Head :- Body of a member of Trait by
% Datum, as library(traits) compiles them: its implementation clause,
% and, the first time for the member and Datum, the dispatch clause and
% the defined fact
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

% Clauses for "Datum implements TA" (an alias: each of its traits;
% once for each trait and Datum)
datum_impl_clauses(TA, Datum, Clauses, Mod) :-
    alias_traits(TA, Traits, Mod),
    traits_impl_clauses(Traits, Datum, Clauses, Mod).

% (TAs: traits or aliases)
tas_impl_clauses([], _, [], _).
tas_impl_clauses([TA|TAs], Datum, Clauses, Mod) :-
    datum_impl_clauses(TA, Datum, Clauses0, Mod),
    tas_impl_clauses(TAs, Datum, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

traits_impl_clauses([], _, [], _).
traits_impl_clauses([T|Ts], Datum, Clauses, Mod) :-
    trait_impl_clauses(T, Datum, Clauses0, Mod),
    traits_impl_clauses(Ts, Datum, Clauses1, Mod),
    append(Clauses0, Clauses1, Clauses).

trait_impl_clauses(Trait, Datum, Clauses, Mod) :-
    ( datum_impl(Trait, Datum, Mod) ->
        Clauses = []
    ; assertz_fact(datum_impl(Trait, Datum, Mod)),
      impl_pred(Trait, IP),
      Impl =.. [IP, Datum],
      Clauses = [Impl]
    ).

% Forget the traits and definitions of Mod (at its end)
clean_traits(Mod) :-
    retractall_fact(trait_def(_, Mod)),
    retractall_fact(trait_member(_, _, _, Mod)),
    retractall_fact(trait_shallow(_, _, _, Mod)),
    retractall_fact(trait_undef(_, _, _, Mod)),
    retractall_fact(shallow_all(_, Mod)),
    retractall_fact(undef_all(_, Mod)),
    retractall_fact(datum_member(_, _, _, _, Mod)),
    retractall_fact(datum_impl(_, _, Mod)),
    retractall_fact(trait_alias(_, _, Mod)),
    retractall_fact(module_impl(_, Mod)).

% An error in the module (it stops its compilation)
tr_error(Msg) :-
    message(error, Msg),
    set_fact(module_error).
