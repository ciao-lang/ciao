:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(title, "Iterative-deepening execution (IDDFS)").

:- doc(author, "Jose F. Morales (major rewrite)").
:- doc(author, "R@'{e}my Haemmerl@'{e}").
:- doc(author, "Manuel Carro").
:- doc(author, "Claudio Vaucheret").
:- doc(author, "Manuel Hermenegildo").

:- doc(module,"This package applies a @em{compiling control} technique
to implement @index{depth-first iterative deepening} (IDDFS) execution
@cite{iterative-deepening}. It changes the usual @em{depth-first}
search rule by @index{iterative-deepening} on those predicates
specifically marked. This is very useful in search problems as an
alternative to, e.g., breadth-first search, when a @concept{complete
proof procedure} is needed (another complete proof procedure is
implemented by the @lib{bf} package(s) for @concept{breadth first
execution}).

When this search rule is used, SLD derivations are explored in a
depth-first manner under an explicit cost bound. The cost of a
derivation is measured using resource metrics such as call depth or
the number of resolution steps. If no solution is found -- or if
additional solutions are requested via backtracking -- the bound is
relaxed and the entire goal is re-executed from the initial state.

Although this strategy may appear inefficient because derivations
explored under smaller bounds are revisited when the bound is
increased, it has been shown that iterative deepening incurs only
about b/(b - 1) times as many expansions as the corresponding
breadth-first strategy (where b is the branching factor of the SLD
tree), while retaining the low memory consumption of depth-first
search.

The following directives can be used to control the search:

@begin{itemize}
@item @tt{:- iterative_opts(Opts)}: select default IDDFS
  parameters @tt{Opts} for predicates using IDDFS.
@item @tt{:- iterative(F/N)}: the predicate @tt{F/N} will be executed
  using the IDDFS search rule with default parameters.
@item @tt{:- iterative(F/N, Opts)}: the predicate @tt{F/N}
  will be executed using the IDDFS search rule the parameters
  specified in @tt{Opts}.
@item @tt{:- iterative(_)} and @tt{:- iterative(_, Opts)}: same as
  above but apply to all predicates in the module. For convenience
  there is a package @lib{sr/idall} that simply adds @tt{:-
  iterative(_)} to the module.
@end{itemize}

The parameters for iterative-deepening are an @tt{[Opt=Value, ...]}
list where the options can be:

@begin{itemize}
@item @tt{init_cutoff}: starting at bound (@tt{0} by default).
@item @tt{next_threshold_fun}: 2-ary predicate that implements the
  next threshold update function, with special value @tt{inc} for +1
  increments, or @tt{exp} for exponential increments (@tt{inc} by
  default).
@item @tt{max_cost}: maximum cost (@tt{unlimited} by default)
@item @tt{metric}: resource to count as depth: @tt{steps} for
  resolution steps, @tt{call_depth} for depth of nested calls
  (default).
@end{itemize}

A predicate @tt{F/N} executed using the IDDFS search rule will start
the execution starting with initial bound @tt{init_cutoff}, and with
cost bound being incremented by the threshold update function. This
predicate computes the new threshold using the previous one. It must
implement a dilating function i.e., the new cost bound must be greater
than the old one. For example, using the @tt{call_depth} metric, to
start with depth 5 and increment by 10 you can write:

@tt{:- iterative(p/1,[init_cutoff=5, next_threshold_fun=f]).}

@tt{f(X,Y) :- Y is X + 10.}

or, alternatively (using the @lib{hiord} package):

@tt{:- iterative(p/1,[init_cutoff=5, next_threshold_fun=(_(X,Y):- Y is X + 10)]).}

@cindex{depth limit}
You can also use a fourth parameter to set a limiting depth. Goals
that reach the given depth limit simply fail. Thus, with the following
directive all goals deeper than 100 will fail:

@begin{verbatim}
:- iterative(p/1,[
    init_cutoff=5,
    next_threshold_fun=(_(X,Y):- Y is X + 10),
    max_cost=100
]).
@end{verbatim}

This is a simple example using this package:

@includecode{id/examples/example_id.pl}

The order of solutions is as follows: first, the shallower ones and
then the deeper ones in the resolution tree. Solutions between two
cutoffs are given in the usual left-to-right order (i.e., the leftmost
branch corresponds to the first unifying clause in the program, as in
depth-first search). For example:

@includecode{id/examples/example2.pl}

@section{Scope of IDDFS}

All predicates specified with the @tt{iterative} directive will be
executed in IDDFS mode for a particular metric and stay in that mode
for all recursive calls also compiled for that metric. Otherwise,
predicates are called in the default DFS strategy.

It is possible to preserve the iterative-deepening behavior for calls to
predicates defined in other modules. These modules should obviously also
use this package. In addition, @em{all} predicates from such modules should
be imported, i.e., the directive @tt{:- use_module(module)}, should be used in
this case instead of @tt{:- use_module(module,[...])}.  Otherwise calls to
predicates outside the module will be treated in the usual way, i.e., by
depth-first execution.
").

:- doc(bug, "Unspecified behaviour occurs if the program uses impure
   features such as cuts, dynamic database updates, or side-effects.").

