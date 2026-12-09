:- use_package([assertions]).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(filetype,package).

:- doc(title,"Stricter ISO-Prolog package").

:- doc(author, "The Ciao Development Team").

:- doc(module,"This package restricts the modules that include it to
   the predicates of the @concept{ISO-Prolog} standard, plus the Ciao
   features that are always there (e.g., the module system) and the
   libraries listed in the @em{Usage and interface} box below (some
   of them, e.g., @lib{format} and @lib{system}, are not ISO).  It is
   used as @tt{:- module(..., ..., [iso_strict]).}

   The predicates are the same as in the default dialect (see
   @ref{Classic Prolog}): those that correspond to ISO predicates
   follow the standard, and are marked accordingly throughout the
   manuals.  So this package changes which predicates a module sees,
   not what they do, and a module that only uses ISO predicates runs
   the same with or without it.

   The known differences from ISO, in both dialects:

   @begin{itemize}
   @item The @decl{char_conversion/2} directive and
     @pred{current_char_conversion/2} are not implemented (there is no
     character conversion table).
   @item The character code 0 is a character: reading the byte 0 from
     a text stream gives the code 0, not a representation error.
   @item Floating point arithmetic gives infinities and NaN (e.g.,
     @tt{log(0)}, @tt{sqrt(-1)}, @tt{1/0.0}) instead of evaluation
     errors.
   @item An operator may be both infix and postfix.
   @item A predicate indicator whose arity exceeds the limit is
     @tt{representation_error(max_procedure_arity)} (ISO has a single
     @tt{max_arity}).
   @item Streams made by other libraries (pipes, sockets, memory
     streams) are text streams that also allow byte input/output (see
     @lib{stream_basic}).
   @end{itemize}
").

:- use_package(iso_strict).

% TODO: 

% @comment{Given that the final version of the ISO standard has only
% been recently published,}

% @comment{On the other hand, Ciao has been reported by independent
% sources (members of the standarization body) to be one of the most
% conforming Prologs at the moment of this writing, and the first one
% to be able to compile all the standard-conforming test cases.}
   
