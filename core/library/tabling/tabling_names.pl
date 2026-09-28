:- module(tabling_names, [producer_name/2, producer_qname/3, user_qname/2],
    [assertions]).

:- doc(title, "Producer names of tabled predicates").

:- doc(module, "Both tabling backends move the clauses of a tabled
   predicate @tt{p/n} to a producer @tt{'p$tab'/n} and leave @tt{p/n} as
   the entry that runs it.  Tables are keyed by the producer goal under
   its qualified name, @tt{'M:p$tab'}.

   The name is a suffix because Ciao's own per-module predicates are
   @tt{'$'}-prefixed and some of them are multifile (@tt{'$u'/2},
   @tt{'$defines'/3}, ...): a producer @tt{'$p'} for a @tt{p} of that
   name and arity would add its clauses to the system's predicate.").

:- use_module(engine(atomic_basic), [atom_concat/3]).

:- pred producer_name(F, P) : atm(F) => atm(P)
   # "@var{P} is the producer of the tabled predicate named @var{F}.".
producer_name(F, P) :- atom_concat(F, '$tab', P).

:- pred producer_qname(M, F, QF) : atm(F) => atm(QF)
   # "@var{QF} is the qualified name of the producer of the tabled
   predicate @var{F} of module @var{M}, the functor its tables are keyed
   by.".
producer_qname(user(_), F, QF) :- !, producer_qname(user, F, QF).   % as module_concat/3
producer_qname(M, F, QF) :-
    atom_concat(M, ':', MC), producer_name(F, P), atom_concat(MC, P, QF).

:- pred user_qname(QF, UF) : atm(QF) => atm(UF)
   # "@var{UF} is the qualified name the user wrote for the producer name
   @var{QF} (@tt{'M:p'} for @tt{'M:p$tab'}), or @var{QF} itself if it
   names no producer.".
user_qname(QF, UF) :- atom_concat(UF, '$tab', QF), !.
user_qname(QF, QF).
