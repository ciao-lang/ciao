:- use_package([assertions]).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(filetype,package).

:- doc(title,"Strict ISO-Prolog package").

:- doc(author, "The Ciao Development Team").

:- doc(module,"This package is meant for the strict mode that the
   @concept{ISO-Prolog} standard asks for: the modules that include it
   see the standard and nothing else.  It is used as
   @tt{:- module(..., ..., [iso_strict]).}, or for every user file and
   module declared with @decl{module/2} with the @tt{--iso-strict}
   option of @apl{ciaoc} and @apl{ciaosh}.

   A module that uses this package sees only the predicates of
   ISO/IEC 13211-1 and its technical corrigenda: not the Ciao
   predicates that other modules see by default (e.g.,
   @pred{atom_number/2}, @pred{length/2} or @pred{format/2}), nor
   DCGs (add the @lib{dcg} package for them).  The module system
   declarations (e.g., @decl{use_module/2}) are still available.

   @begin{alert}
   @bf{Work in progress:} only the predicates are restricted.  The
   Prolog flags, the evaluable functors of arithmetic, and the options
   of @pred{open/4}, @pred{read_term/3} and @pred{write_term/3} still
   include the Ciao extensions.
   @end{alert}

   See @lib{iso} for the ISO-Prolog levels that Ciao offers and the
   known differences from the standard.
").

:- use_package(iso_strict).
