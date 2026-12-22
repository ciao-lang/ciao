:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(title,"Pattern-matching rules").
:- doc(author, "Jose F. Morales").

:- doc(module, "This package defines predicates by @em{pattern-matching
   rules} @cite{zhou15:picat-book}, written with @tt{=>} instead of
   @tt{:-}:

@begin{verbatim}
Head => Body.
Head, Guard => Body.
Head ?=> Body.
Head, Guard ?=> Body.
@end{verbatim}

   A rule applies to a call when the call is an instance of @var{Head}
   (one-way matching: the variables of the call are not bound to match
   the head) and then @var{Guard}, if any, succeeds. Rules are tried in
   order:

   @begin{itemize}
   @item a rule with @tt{=>} commits to its body: the rules after it are
     not tried for that call;
   @item a rule with @tt{?=>} does not commit: on backtracking, the rules
     after it are tried as well;
   @item a call to which no rule applies raises
     @tt{error(no_matching_head, Name/Arity)} if every clause of the
     predicate is a @tt{=>} rule; if the predicate has a @tt{?=>} rule or
     an ordinary clause, which do not commit, such a call fails.
   @end{itemize}

   The rules are compiled to clauses whose heads have only variables,
   with the matching done by @pred{nonvar/1} checks, unifications with
   the fresh variables of the pattern, and @pred{==/2} for a variable
   that appears twice in the pattern. With the @lib{fsyntax} package, the
   head can also be functional, @tt{Head := Value => Body}: a rule of the
   predicate with one more argument, under the same rules.

   For example, in this module @tt{sumlist(aaa, S)} raises an error,
   since no rule of @tt{sumlist_/3} applies and all its rules commit, and
   @tt{pmember/2} enumerates the members of a list and fails for anything
   else, since it has a @tt{?=>} rule:

@includecode{pmrule/examples/test1.pl}

   @begin{alert}
   This is an experimental package, use with care (see @tt{pmrule_tr}
   source documentation for details).
   @end{alert}
").

:- doc(bug, "The operator @tt{=>} has another priority in the
   @lib{assertions} package (975, here 1150).").
