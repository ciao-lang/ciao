:- module('regtypes_tr.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for the translation of regtype declarations").

:- doc(module, "A @tt{regtype} declaration is translated into a
   @tt{prop} assertion with @tt{regtype} among its global properties.
   These tests check that it goes into the global properties of the
   last field, whatever the fields, so that the assertion is still
   about the declared predicate.").

:- use_module(library(regtypes/regtypes_tr), [expand_regtypes/2]).

:- op(1150, fx, (regtype)).
:- op(1150, xfx, (regtype)).

:- pred translates(In, Out) # "@var{In} is translated into @var{Out},
   with the same variables.".

translates(In, Out) :-
    expand_regtypes(In, Out0),
    Out0 == Out.

% ---------------------------------------------------------------------------
:- doc(section, "No fields").

:- test translates(In, Out)
   : (In = (:- regtype p(X)), Out = (:- prop p(X) + regtype))
   + not_fails.

:- test translates(In, Out)
   : (In = (:- regtype p/1), Out = (:- prop p/1 + regtype))
   + not_fails.

:- test translates(In, Out)
   : (In = (:- regtype p(X) # "C."), Out = (:- prop p(X) + regtype # "C."))
   + not_fails.

:- test translates(In, Out)
   : (In = (:- check regtype p(X)), Out = (:- check prop p(X) + regtype))
   + not_fails
   # "With a status.".

% ---------------------------------------------------------------------------
:- doc(section, "Fields").

:- test translates(In, Out)
   : (In = (:- regtype p(X) + g(X)), Out = (:- prop p(X) + (g(X), regtype)))
   + not_fails
   # "Global properties.".

:- test translates(In, Out)
   : (In = (:- regtype p(X) : c(X) # "C."),
      Out = (:- prop p(X) : c(X) + regtype # "C."))
   + not_fails
   # "Calls.".

:- test translates(In, Out)
   : (In = (:- regtype p(X) => s(X)), Out = (:- prop p(X) => s(X) + regtype))
   + not_fails
   # "Success.".

:- test translates(In, Out)
   : (In = (:- regtype p(X) :: d(X) # "C."),
      Out = (:- prop p(X) :: d(X) + regtype # "C."))
   + not_fails
   # "Compatibility.".

:- test translates(In, Out)
   : (In = (:- regtype p(X) :: d(X) : c(X) => s(X) + g(X) # "C."),
      Out = (:- prop p(X) :: d(X) : c(X) => s(X) + (g(X), regtype) # "C."))
   + not_fails
   # "All of them.".

:- test translates(In, Out)
   : (In = (:- check regtype p(X) : c(X)),
      Out = (:- check prop p(X) : c(X) + regtype))
   + not_fails
   # "Calls, with a status.".

:- test translates(In, Out)
   : (In = (:- regtype p(X) : (a : b)), Out = (:- prop p(X) : (a : b) + regtype))
   + not_fails
   # "Calls with a @tt{:} of their own, which is not taken for another
      field.".
