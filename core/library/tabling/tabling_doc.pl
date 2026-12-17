:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(title,"Tabling execution").
 %% :- doc(subtitle,"(Using O-CHAT Technique)").

:- doc(filetype, package).
:- doc(stability,beta).

:- doc(author,"Pablo Chico de Guzm@'{a}n Huerta").
:- doc(author,"Joaqu@'{i}n Arias").
:- doc(author,"Jose F. Morales (GC support, optimizations)").
:- doc(author,"The Ciao Development Team").

:- doc(module, "This library package allows the evaluation of
   predicates using tabled resolution (@em{tabling}). Tabling is an
   alternative execution strategy for logic programs that records
   calls and their answers in order to reuse them in future calls. It
   improves Prolog declarativity and can improve efficiency by
   avoiding repeated computations
   @cite{tamaki.iclp86-short,Warren92-short}. Tabling is guaranteed to
   terminate when Prolog programs have the @em{bounded term-depth
   property}. Some examples of the use of tabling can be found at the
   end of this section.

   @section{Tabling}

   Adding a @decl{table/1} declaration to a predicate makes the
   compiler and run-time system distinguish the first occurrence of a
   tabled goal (the @em{generator}) and subsequent calls which are
   identical up to variable renaming (the @em{consumers}).  The
   generator applies resolution using the program clauses to derive
   answers for the goal.  Consumers @em{suspend} the current execution
   path (using implementation-dependent means) and move to a different
   branch.  When such an alternative branch finally succeeds, the
   answer generated for the initial query is inserted in a table
   associated with the original goal. This makes it possible to
   reactivate suspended calls and to continue execution at the point
   where it was stopped. Thus, consumers do not recompute those calls,
   but obtain instead the answers from the table where they have been
   previously inserted by the producer.

   Predicates not marked as tabled are executed following standard SLD
   resolution.  They are not entirely unaffected: the engine support this
   library needs has a cost even for code that never tables (see
   @em{Selecting a tabling approach} below).

   Both tabling approaches (see below) use @em{local scheduling}
   @cite{freire98:scheduling}: the tabled calls that depend on each
   other (a strongly connected component of the calls) are evaluated
   together, and none of their answers is returned to a caller outside
   the component before the component completes.  A caller therefore
   sees only complete tables, so pruning its search (@pred{once/1}, the
   condition of an if-then-else) leaves no table incomplete; its first
   answer costs the evaluation of the whole component; and a call with
   infinitely many answers never returns (the copying approach's tables
   @tt{as on_demand} return their answers as they are asked for, without
   completing: faster when a query takes only a few answers of a large
   table, slower per answer when it takes them all).

   Tabling is @em{variant} tabling @cite{Rao96athread-short}: two calls
   or two answers are the same only when they are identical up to
   variable renaming.

   By declaring a predicate as tabled, a program translation is
   performed to abstract the use of internal tabling primitives for
   the user. A consumer is suspended by @em{freezing}: its frames stay
   in place behind frozen segments of the stacks, protected by freeze
   registers as in the SLG-WAM, while the bindings that backtracking
   undoes are saved out of place, as in CHAT
   @cite{demoen99:chat_complexity}, to be replayed when it resumes.
   Suspension is therefore O(1) in the depth of the suspended stack,
   resumption is one pass over the saved bindings, and the frozen stack
   stays pinned until its SCC completes.

   @section{Selecting a tabling approach}

   Ciao provides two tabling approaches; the engine is built with at
   most one, selected with the @tt{core:tabled_execution} configuration
   flag, and this package is that approach's -- a program says
   @tt{:- use_package(tabling)} under either:

   @begin{itemize}
   @item @tt{freezing} (the default) -- this library.  Suspension is
     O(1) in the depth of the suspended stack and resumption replays
     the undone bindings.  The engine needs @em{frozen segments}
     (@tt{core:frozen_segments}, implied): a frozen-choicepoint test on
     every choicepoint operation and every untrail, which costs 6-7%
     on backtracking-heavy code whether it tables or not.
   @item @tt{copying} -- copying based (experimental, not in the
     distribution): suspension captures a delimited continuation.
   @item @tt{no} -- neither.
   @end{itemize}

   Both read the same declarations and give the same answers; what only
   one of them has is refused by the other, with the reason, at compile
   time or when called:

   @begin{itemize}
   @item copying only: @tt{:- table p/n as on_demand}, well-founded negation
     (@tt{tnot/1}, @tt{wfs/2}).
   @item freezing only: per-table abolish (@pred{abolish_table/1},
     @pred{abolish_table_pred/1}, @pred{abolish_module_tables/1}),
     @pred{tabling_stats/0} and the tabling flags.
   @item both: variant tabling (also declared @tt{:- table p/n as
     variant}), moded tables (see below), TCLP (@tt{:- active_tclp}, with
     the same solver hooks), @pred{abolish_all_tables/0}.
   @item neither: a moded declaration in a module with
     @tt{:- active_tclp}, where the constraint solver decides which
     answer subsumes which (the predicate is tabled without the modes);
     an aggregate over constraints is a solver's, such as
     @tt{tclp_aggregates}'s.  Nor several aggregated positions when one is
     @tt{sum}, @tt{count} or @tt{po(Leq)}, which aggregate a single
     position (tabled without the aggregates).  Nor any other table
     attribute, which both report as unknown.
   @end{itemize}

   In a build with neither approach, loading this library works and its
   first tabled call raises an existence error.

   @section{Moded tables}

   A @em{moded} declaration writes an aggregate in some argument
   positions, and the answers that agree on the other positions (an
   @em{index}) are folded into one: answer subsumption
   @cite{swift10:answer-subsumption}, or mode-directed tabling
   @cite{guo08:mode-directed}.  For example, @tt{:- table sp(_,_,min)}
   keeps, for each value of the first two arguments, the least third one.
   The aggregates are @tt{min}, @tt{max}, @tt{lattice(Join)} (the join of
   a user lattice, e.g. set union) and @tt{po(Leq)} (the maximal answers
   under a partial order, e.g. a Pareto frontier), which fold as answers
   are stored, and @tt{sum} and @tt{count}, which fold the stored answers
   when the table is read.  @var{Join} and @var{Leq} are predicates of the
   module, named either by their name or by their predicate indicator:
   @tt{lattice(or)} or @tt{lattice(or/3)}, @tt{po(leq)} or
   @tt{po(leq/2)}.  @var{Join} is called as @tt{Join(Old, New, Joined)},
   with the value kept so far and the new one, and what it returns is
   kept, even when it is neither of them (e.g. a term @tt{or(Old, New)}
   building a formula; but see below); @var{Leq} as @tt{Leq(A, B)}, true
   when @var{A} is below @var{B}.  Several positions
   may be aggregated when each is @tt{min}, @tt{max} or
   @tt{lattice(Join)}: they fold independently, per index.  Answers agree
   on an index when they are variants there, and an answer finds its index
   with one lookup, so its cost does not grow with the number of indexes.
   @lib{tabling/lattice_ops} has the details.

   @var{Join} should be the join of a lattice.  Two things depend on it:

   @begin{itemize}
   @item @em{Termination}.  Each time the value kept for an index changes,
     the derivations that used it are tried again with the new one, until
     no value changes.  So @var{Join} must reach a fixpoint: joining a
     value with itself, or with one that it already includes, must give it
     back, identical (@pred{==/2}), as the join of a lattice does (it is
     idempotent and absorptive), and a value must not be able to grow
     forever.  For example, the union of sets of nodes of a graph reaches
     one, if each set is written in one way only, e.g. as a sorted list.  A
     join that builds terms does not: if @tt{V} is @tt{or(Old, New)},
     joining @tt{New} again gives @tt{or(V, New)}, a new value.  With such
     a join a call terminates only where the derivations are finite, that
     is, where no answer depends on itself: the formula of the paths
     between two nodes can be built over an acyclic graph, but over a cycle
     it grows without end.
   @item @em{The value a call gets}.  It is the last one recorded for the
     index, and a table records a value only once.  So @var{Join} must be
     monotone: it must not go back to a value that it has left.  For
     example, with a join that always returns @tt{New}, the answers
     @tt{a}, @tt{b} and @tt{a}, in this order, give @tt{b}, not @tt{a}.
   @end{itemize}

   @section{Tabled Constraint Logic Programming}

   The TCLP implementation allows the combination of tabling with
   constraints. The initial implementation described in
   @cite{chico-tclp-flops2012-large} has been modified by a modular
   implementation, called Mod TCLP, which is described in
   @cite{TCLP-tplp2019}. By using the Mod TCLP interface of a
   constraint solver, e.g., @decl{:- use_package(t_clpq)}, the
   tabling engine uses the entailment check provided by the constraint
   solver to detect more particular calls / answers.

   The TCLP interface of a constraint solver must implement the
   following interface:

@begin{verbatim}
call_domain_projection/2
answer_domain_projection/2
call_store_projection/3
answer_store_projection/3
call_entail/2
answer_check_entail/3
apply_answer/2
@end{verbatim}

@noindent
   as an API for the tabling engine. Some examples of TCLP interfaces
   are @tt{different_constraints}, @tt{t_clpq}, and @tt{t_clpr}
   libraries.  Some examples of the use of TCLP can be found at the
   end of this section (with some examples of the TCLP interface).

   @section{Some TCLP applications}

   The current implementation of Mod TCLP has been used to develop
   more complex applications such as for implementing an Abstract
   Interpretation Algorithm @cite{arias19:ciaopp-tclp} or for
   Incremental Evaluation of Lattice-Based Aggregates in Logic
   Programming, described in @cite{atclp-padl2019}, and available as
   the Ciao @tt{:- use_package(tclp_aggregates)} bundle.

@comment{
   item  The Implementation of an Abstract Interpretation Algorithm
     described in cite{arias19:ciaopp-tclp}:

     Abstract interpretation requires a fixpoint computation. PLAI is
     a fixpoint algorithm implemented by the abstract interpreter of
     CiaoPP, an analyzer and optimizer suite for logic programs, part
     of the Ciao development environment. In this paper, we adapt the
     existing PLAI implementation in CiaoPP using tabled constraint
     logic programming. The tabling engine is used to compute the
     fixpoint and the constraint engine computes the LUB of the
     abstract substitutions of different clauses. That provides, on
     one hand, much simpler code since the fixpoint computation is
     taken care of by the underlying tabling machinery, and, in most
     cases, performance gains, since some crucial operations (such as
     branch switching and resumption) are executed by the tabling
     engine. Determining that the fixpoint has been reached uses
     semantic equivalence, e.g., whether syntactically different
     representations of an abstract substitution actually refer to the
     same element in the abstract domain. This is delegated to the
     abstract domain operations, transparently to the analyzer. As a
     result, the tabling analyzer can reuse answers in more cases than
     if syntactical equality were used to detect repeated calls, and
     better performance, even taking into account the additional cost
     associated to these checks, is achieved. The implementation
     presented is based on the TCLP framework available in Ciao
     Prolog. It is one-third the size of the initial fixpoint
     implementation we started with, and its performance has been
     evaluated by analysing several programs with different abstract
     domains.

   item Incremental Evaluation of Lattice-Based Aggregates in Logic
     Programming described in @cite{atclp-padl2019} and available as a
     bundle, @tt{:- use_package(tclp_aggregates)}, in the current
     distribution of Ciao:

     Aggregates are used to compute single pieces of information from
     separate data items, such as records in a database or answers to
     a query to a logic program. The maximum and minimum are
     well-known examples of aggregates. The computation of aggregates
     in Prolog or variant-based tabling can loop even if the aggregate
     at hand can be finitely determined. When answer subsumption or
     mode-directed tabling is used, termination improves, but the
     behavior observed in existing proposals is not consistent. We
     present a framework to incrementally compute aggregates for
     elements in a lattice. We use the entailment and join relations
     of the lattice to define (and compute) aggregates and decide
     whether some atom is compatible with (entails) the aggregate. The
     semantics of the aggregates defined in this way is consistent
     with the LFP semantics of tabling with constraints. Our
     implementation is based on the TCLP framework available in Ciao
     Prolog, and improves its termination properties w.r.t. similar
     approaches. Defining aggregates that do not fit into the lattice
     structure is possible, but some properties guaranteed by the
     lattice may not hold. However, the flexibility provided by this
     possibility justifies its inclusion. We validate our design with
     several examples and we evaluate their performance.
}
  
").

:- doc(usage, "The engine must be built with a tabling approach, selected
   with the @tt{core:tabled_execution} configuration flag: @tt{freezing}
   (the default) or @tt{copying}.  See @em{Selecting a tabling approach}
   for what each one costs and provides.").

:- doc(appendix, "
   @subsection{Some examples using Tabling} 

   We now illustrate some of the uses of the package of tabling
   through examples.  The following example defines a simple predicte
   @tt{path(X,Y)} which returns the transitive closuer of @tt{edge/2}
   without entering loops:

@begin{verbatim}
:- use_package(tabling).
:- table path/2.

path(X,Y) :- path(X,Z), edge(Z,Y).
path(X,Y) :- edge(X,Y).

edge(a,b).
edge(b,a).
@end{verbatim}

   Other examples can be found in the source and library directories
   and in @cite{pablo-phd}.

   @subsection{Some examples using Tabled Constraint Logic Programming}

   We now illustrate some of the uses of the package of t_clpq through
   examples.  The following example defines a simple predicte
   @tt{fibonacci(N,F)} which returns the fibonacci number @tt{F} given
   the index @tt{N} and returns the index @tt{N} given the fibonacci
   number @tt{F}:

@begin{verbatim}
:- use_package(tabling).
:- use_package(t_clpq).
:- table fibonacci/2.

fibonacci(0, 0).
fibonacci(1, 1).
fibonacci(N, F) :-
    N .>=. 2,
    N1 .=. N - 1,
    N2 .=. N - 2,
    F1 .>=. 0,
    F2 .>=. 0,
    F .=. F1 + F2,
    fibonacci(N1, F1),
    fibonacci(N2, F2).
@end{verbatim}

   Other examples can be found in the source and library directories
   and in @cite{TCLP-tplp2019}.  @subsection{Some examples of TCLP
   interface}

   We now illustrate the implementation of a TCLP interface to link a
   constraint solver wiht the tabling engine through examples.  The
   following example defines the interface of @tt{clpq} wiht the
   tabling engine:

@begin{verbatim}
:- use_package(clpq).
:- use_module(library(clpq/clpq_dump), [clpqr_dump_constraints/3]).
:- active tclp.

call_domain_projection(Vars, st(Vars,_)).
call_entail(st(Vars,_), st(FGen-ProjGen)) :-
       Vars = FGen, clpq_entailed(ProjGen).
call_store_projection(_, st(Vars,_), st(F,Proj)) :-
       clpqr_dump_constraints(Vars, F , Proj).

answer_domain_projection(Vars, st(F,Proj)) :-
       clpqr_dump_constraints(Vars, F, Proj).
answer_check_entail(st(F,_), st(FAns,ProjAns), 1) :-
       F = FAns, clpq_entailed(ProjAns), !.
answer_check_entail(st(F,Proj), st(FAns,ProjAns), -1) :-
       F = FAns, clpq_meta(ProjAns), clpq_entailed(Proj).
answer_store_projection(_, St, St).

apply_answer(Vars, st(FAns,ProjAns)) :-  
       Vars = FAns, clpq_meta(ProjAns).
@end{verbatim}
       
   Other examples can be found in the source and library
   directories and in @cite{TCLP-tplp2019}.
").

:- doc(bug, "This implementation of tabling is a beta version. Tabled
   predicate execution is currently incompatible with several Ciao
   features including some cuts, and parallelism.").

:- doc(bug, "The implementation of Mod TCLP is an alpha version that
   requires futher improvements.").

:- doc(table/1,"It declares a tabled predicate.").

:- new_declaration(table/1).

% :- new_declaration(const_table_module/1).
