:- use_package([assertions,regtypes]).
:- doc(nodoc,assertions). 
:- doc(nodoc,assertions_basic). 
:- doc(nodoc,regtypes). 

:- doc(title, "Constraint programming over finite domains (new)").
:- doc(author, "Emilio Jes@'{u}s Gallego Arias").
:- doc(author, "R@'{e}my Haemmerl@'{e}").
:- doc(author, "Jose F. Morales").
:- doc(copyright,"@include{FreeDocLicense.lpdoc}").

:- doc(summary, "An implementation of constraint programming over
   finite domains.").

:- use_module(library(clpfd/clpfd_rt)).
:- include(library(clpfd/clpfd_ops)). 

:- doc(module,"This package extends Ciao with constraints over finite
domains (FD). The solver is an instance of the Constraint Logic
Programming (CLP) scheme as introduced by Jaffar and Lassez
@cite{jaff87-short}. It uses classical propagation techniques
as described in Van Hentenryck's book @cite{VanHen} and Diaz's clp(FD)
implementation @cite{clpfd}.

The package provides predicates for checking consistency of FD
constraints. A FD is a small subset of integers, and FD constraints are
relations over integer. Hence only integer or variables are allowed in
such constraints. FD variables (i.e., variables that occur in an FD
constraint) get associated with a domain either explicitly declared by the
program or implicitly imposed by the solver.  As soon as variables get
an empty domain the computation fails, hence forcing backtracking.

The package defines basic operators, automatically imports basic
constraints and enumerating predicates from the module
@lib{clpfd_rt}, and provides high-level
@ref{Meta-Constraints} through a transparent compilation process.

@section{Completeness Considerations}

For efficiency reason, the solver is not complete on non-ground
constraints, in the sense that it may not be able to determine that a
set of constraints is actually satisfiable. In such cases, the system
silently succeeds. To ensure full completeness, the programmer may use
the @pred{labeling/2} predicate that uses an automatic backtracking
search to find ground solutions for a list of FD variables. Labeling is
complete, always terminates, and yields no redundant solutions.
See an example of use of labeling in the following @ref{Example}.

On success, the top-level will display the domain associated with each FD
variable remaining free in the query, and the constraints posted on
those variables that still have free variables. The domains should not
be understood as values permitted for the corresponding variables, but
only as values not excluded by the incomplete propagation mechanism of
the solver: the constraints are what an answer means. The same domains
and constraints are given by @pred{copy_term/3} (as its goals), for the
variables of the term copied and for all those related to them by
constraints. The domain of a
variable can also be obtained with @pred{fd_dom/2}, its size with
@pred{fd_size/2}, and its bounds with @pred{fd_min/2} and
@pred{fd_max/2} (or @pred{fd_inf/2} and @pred{fd_sup/2}).


@section{Meta-Constraints}

There are six meta-constraints, namely @pred{#=/2} (constraint
equal), @pred{#\\\\=/2} (constraint not equal), @pred{#</2} 
(constraint less than), @pred{#=</2} (constraint less or equal), 
@pred{#>/2} (constraint greater than), and @pred{#>=/2} (constraint 
greater or equal). These meta-constraints are
defined over arithmetic expressions with FD variables (see regular type
@pred{fd_expr/1} in module @lib{clpfd_rt}.).  Such constraints are
\"meta\" in the sense that their arguments are interpreted at
compile-time when possible, and otherwise when the constraint is
called, and all variables occurring free in the arguments when it is
called are implicitly constrained to take integer values only. Hence a
variable bound to an FD expression before the call stands for that
expression: the call

@begin{verbatim}A = X + Y, A #> Z.@end{verbatim}

is equivalent to @tt{X + Y #> Z}, while a variable constrained in this
way cannot be unified with an FD expression later: the call

@begin{verbatim}A #> Z, A = X + Y.@end{verbatim}

raises @tt{type_error(integer, X + Y)}. It is possible to view
meta-constraints as a convenient way to define an infinite number of FD
constraints. For instance @tt{A #> Z} and @tt{X + Y #> Z} can be
considered respectively as binary and ternary constraints over FD
variables.

It is possible to delay the interpretation of a meta-constraint to call
time by explicitly prefixing it with @lib{clpfd_rt}, as in
@tt{clpfd_rt:(A #> Z)}.

@section{Reified Constraints}

The truth value of a meta-constraint or of a domain constraint
(@pred{in/2}), 1 or 0, can be reflected in a variable, and constraints
can be combined with propositional connectives into Boolean expressions
(see regular type @pred{fd_bool_expr/1}): @tt{#\\\\ P} (negation),
@tt{P #/\\\\ Q} (conjunction), @tt{P #\\\\/ Q} (disjunction),
@tt{P #\\\\ Q} (exclusive or), @tt{P #==> Q} (implication),
@tt{P #<== Q} (reverse implication) and @tt{P #<==> Q} (equivalence).
For instance, the call

@begin{verbatim}(X #= 1) #<==> B@end{verbatim}

makes @var{B} 1 if @var{X} is 1 and 0 if it is not, while

@begin{verbatim}X #= 1 #\\/ Y #= 1@end{verbatim}

requires @var{X} or @var{Y} to be 1, and gives @var{Y} the value 1 as
soon as @var{X} cannot be 1. Equivalence and implication can also be
written @tt{#<=>} and @tt{#=>}, and reverse implication @tt{#<=},
which is deprecated, since it means @tt{=<} in other systems.

@section{Errors}

A construct that the solver does not support raises an error, rather
than failing:

@begin{itemize}

@item a float in an FD expression raises
@tt{type_error(integer, Float)}, and any other term that is not an FD
expression @tt{type_error(evaluable, Name/Arity)};

@item a term that is not a range expression (see
@pred{fd_range_expr/1}) raises @tt{domain_error(clpfd_domain, Domain)}
in @pred{in/2};

@item unifying an FD variable with a term that is not an integer raises
@tt{type_error(integer, Term)};

@item an unknown labeling option raises
@tt{domain_error(labeling_option, Option)}, and labeling a variable
whose domain is infinite raises an instantiation error.

@end{itemize}

@section{Example}

The problem is to put N queens on an NxN chessboard so that there is
no pair of queens threatening each other.  Each variable is a
queen. Each queen has a designated row. The problem is to find a
different column for each one.

The main constraint of the problem is that no queen threaten
another. This is encoded by the @tt{diff/3} predicate and should hold
for any pair of queens.

The main call is @tt{queens(N, L, Lab)} which looks for a solution
@tt{L} for the @tt{N} queens problem using labeling @tt{Lab}.  Observe
the call to @tt{labeling/2} at the end of definition of @tt{queens/3},
which tries to find a solution for the problem.

@includecode{clpfd/examples/queens.pl}

").

:- doc(bug, "See clpfd/clpfd_options for a list of configurable
   options in the solver. This part is undocummented.").

%:- regtype clpfd_expr(Exp) # "@var{Exp} is a an clpfd expression".
