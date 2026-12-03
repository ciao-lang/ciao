:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(title, "Constraint programming over rationals").
:- doc(author, "Christian Holzbaur").
:- doc(author, "Daniel Cabeza").
:- doc(author, "Samir Genaim (Meta-programming predicates)").

:- doc(module, "
@begin{alert}
@bf{Warning}: This package is currently being adapted to the new
characteristics of the Ciao module system. This new version works
right now with limitations, but it is under further development at the
moment. Use with (lots of) caution.
@end{alert}
").

%% We include this file here so that the operators 
%% appear in the documentation.

:- include(library(clpqr/clpqr_ops)).

:- doc(bug, "With both packages, @lib{clpq} and @lib{clpr}, in one
module (or in the toplevel), constraints must be qualified, e.g.,
@tt{clpq_meta:(X .>. 3)} or @tt{clpr_meta:(X .>. 3)}: the unqualified
ones mix the code of both solvers. This is not needed in modules that
use only one of them.").

:- doc(bug, "A variable cannot have constraints of both CLP(Q) and
CLP(R) (it is an error).").

:- doc(bug, "The constraints in @tt{@{...@}} are translated each time
they are called, as by @pred{clpq_meta/1}, which is slower than the dot
operators.").

:- doc(appendix, "

@subsection{Some CLP(Q) examples}

@noindent
(Other examples can be found in the source and library directories.)

@begin{itemize}
@item 'Reversible' Fibonacci (clpq):
@end{itemize}

@includecode{clpqr/examples/fib_q}

@begin{itemize}
@item Matrix multiplication (clpq):
@end{itemize}

@includecode{clpqr/examples/mmatrix_q}

@begin{itemize}
@item Queens (clpq):
@end{itemize}

@includecode{clpqr/examples/nqueens_q}

@subsection{Meta-programming with CLP(Q)}

The implementation of CLP(Q) in Ciao compiles the constraints in the program to
a sequence of calls to the underlying constraints solver (at compile-time). 
This results in efficient implementation, since the structure of the
constraints is processed only at compile-time, but requires the constraints to
be known at static time which can be a limitation for metaprogramming-based
applications such as static program analyzers. For example, the call:

@begin{verbatim}
  ?- X=(A+B), Y=(C-D), X .>. Y.

  no
@end{verbatim}

fails because @var{X} @pred{.>.} @var{Y} is translated first to a sequence of
calls that require (when they invoked) @var{X} and @var{Y} to be either numbers
or free variables. To overcome this limitation, you can use @pred{clpq_meta/1}
which delays the translation of the constraints from compile-time to run-time
(i.e., when @pred{clpq_meta/1} is called), For example:

@begin{verbatim}

?- X=(A+B),Y=(C-D), clpq_meta([X .>. Y]).

X = A+B,
Y = C-D,
C.<.D+A+B ?

@end{verbatim}

A constraint called as a goal (e.g., through @pred{call/1}, or in
clauses executed breadth-first, see @lib{bf}) is also translated when
it is called, as by @pred{clpq_meta/1}.

The argument of @pred{clpq_meta/1} accepts a goal or lists of goals,
where each goal is limited to conjunctions, disjunctions, or CLP(Q)
constraints.  Other operations on constraints which are extensively
used in meta-programming, in particular in static program analysis,
are @em{projection} and @em{entailment check}. The projection
operation restricts the constraints (that are available in the store)
to a given set of variables and turns the answer into terms. You can
use the multifile predicate @pred{dump_constraints/3} for that
purpose:

@begin{verbatim}

?- A .>. C, C .>. B, dump_constraints([A,B],[X,Y],Cs).

Cs = [X.>.Y],
C.>.B,
C.<.A ?

?- C=(B+D), clpq_meta([A .>. C, D .>. 0]), dump_constraints([A,B],[X,Y],Cs).

C = B+D,
Cs = [Y.<.X],
D.<. -B+A,
D.>.0 ?

@end{verbatim}

The @em{entailment check} is used to check if a list of constrains is entailed
by the store. You can use the predicate @pred{clpq_entailed/1} for that
purpose:

@begin{verbatim}

?- A .>. C, C .>. B, B .>. D, clpq_entailed([ A .>. B, A .>. D]).

B.>.D,
C.>.B,
C.<.A ?

yes

?- A .>=. B, clpq_entailed([ A .>. B ]).

no

@end{verbatim}

@subsection{Standard names}

As in SICStus, SWI, XSB and YAP, constraints can also be posted with
@pred{@{@}/1}, which takes a conjunction of comparisons written with the
ISO operators (@tt{=:=}, or @tt{=}, @tt{=\\\\=}, @tt{<}, @tt{=<},
@tt{>} and @tt{>=}) or with the dot ones, e.g.:

@begin{verbatim}
?- {2*X + Y =:= 10, X - Y >= 2}.
@end{verbatim}

This syntax is only for compatibility, and it is not recommended in
Ciao: the syntax extensions that use @tt{@{...@}} for blocks (e.g.,
@lib{statevars}, @lib{loops} or @lib{fsyntaxplus}) take it first. In a
module that uses them, @tt{@{X >= 2@}} is a block that calls the
arithmetic comparison @tt{>=}, not a constraint. Use the dot operators
instead, which are constraints also inside those blocks, or qualify it:
@tt{clpq_meta:@{X >= 2@}} (@tt{clpr_meta} for CLP(R)) is not a block.

@pred{entailed/1} and @pred{dump/3} are the same as
@pred{clpq_entailed/1} and @pred{dump_constraints/3}; both
@pred{entailed/1} and @pred{clpq_entailed/1} accept one constraint, a
conjunction or a list of them, written as in @pred{@{@}/1}. In
@pred{@{@}/1} and @pred{entailed/1}, what is not a constraint is an
error (@tt{type_error(constraint, C)}).

").


%% @begin{itemize}
%% @item Critical (cpm critical path routine, clpq):
%% @end{itemize}
%% 
%% @includecode{examples/critical}

