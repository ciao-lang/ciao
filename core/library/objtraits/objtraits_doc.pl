:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(filetype, package).

:- doc(title, "Traits of objects (objtraits)").

:- doc(stability, devel("Experimental: it aims at replacing the
   @lib{traits} package.  Syntax and semantics may change without
   warning or deprecation period.")).

:- doc(module, "This package defines @em{traits}: named sets of members
   (predicates) that objects, named by atoms (@em{datums}), implement.
   A trait is defined in one module; the modules that implement or call
   it import that module.

   @section{Defining a trait}

   A module that declares a trait is its defining module: it exports
   the predicates of the members and records the trait in its interface.

@begin{verbatim}
:- module(shapes, [], [objtraits]).
:- trait(shape, [area/1, name/1]).
:- allow_undefined(shape.name/1).    % an optional member
:- trait(named, [label/1]).
:- trait_alias(figure, [shape, named]).
@end{verbatim}

   Members are required (every datum that implements the trait defines
   them) unless declared @tt{:- allow_undefined(T)} or
   @tt{:- allow_undefined(T.F/N)}; calls to an undefined optional member
   fail.  An alias names a group of traits with no member in two of
   them: implementing or calling through it is implementing or calling
   the trait with that member.  A member @tt{map(M, T2)} is the member
   @tt{M/2}, a map from keys to objects that implement @tt{T2}.

   @section{Implementing a trait}

@begin{verbatim}
:- module(sq, [], [objtraits]).
:- use_module(shapes).
:- impl(shape, sq).
(sq as shape).area(4).
(sq as shape).name(square).
@end{verbatim}

   @tt{:- impl(T, D)} says that the datum @tt{D} implements @tt{T} (a
   trait or an alias), and each head @tt{(D as T).m(...)} defines a
   member, with the usual clause bodies (also in functional notation,
   @tt{(sq as shape).area := 4}).  A head before the @tt{:- impl} of its
   datum, a member that the trait does not have, or a missing required
   member is an error.

   @section{Calling a member}

@begin{verbatim}
:- module(main, [main/0], [objtraits]).
:- use_module(shapes).
:- use_module(sq, []).
main :- (sq as shape).area(A), display(A), nl.
@end{verbatim}

   A call @tt{(X as T).m(...)} with @tt{T} known is a direct call of
   the member (@tt{X} may be a variable); with @tt{T} known only at run
   time it is @pred{obj_invoke/3}.  @lib{objtraits_rt} also gives
   @pred{obj_defines/3} (the datum defines a member) and
   @pred{obj_implements/2} (the datum implements a trait).").
