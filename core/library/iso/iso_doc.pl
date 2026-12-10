:- use_package([assertions]).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(filetype,package).

:- doc(title,"ISO-Prolog package").

:- doc(author, "The Ciao Development Team").

:- doc(module,"This package restricts the modules that include it to
   the predicates of the @concept{ISO-Prolog} standard (ISO/IEC
   13211-1 and its technical corrigenda), plus the Ciao features that
   are always there (e.g., the module system) and the libraries listed
   in the @em{Usage and interface} box below (some of them, e.g.,
   @lib{format} and @lib{system}, are not ISO).  It is used as
   @tt{:- module(..., ..., [iso]).}, or for every user file and
   module declared with @decl{module/2} with the @tt{--iso} option of
   @apl{ciaoc} and @apl{ciaosh}.

   Beyond ISO, such modules also get the options of @pred{open/4},
   @pred{read_term/3} and @pred{write_term/3}, the Prolog flags and the
   evaluable functors that Ciao adds (see their documentation), and
   may use other packages (e.g., @lib{fsyntax} or @lib{assertions}).

   Ciao offers ISO-Prolog at three levels:

   @begin{description}
   @item{@lib{classic}} The default dialect (see @ref{Classic
     Prolog}): the ISO predicates together with the classical Prolog
     predicates and other Ciao libraries.
   @item{@lib{iso}} This package: ISO-Prolog, plus Ciao functionality
     that does not conflict with the standard.
   @item{@lib{iso_strict}} The strict mode that the standard asks for,
     with no extensions (work in progress, see @lib{iso_strict}).
   @end{description}

   Unless documented otherwise, the predicates are the same in all of
   them: those that correspond to ISO predicates follow the standard,
   and are marked accordingly throughout the manuals.

   The known differences from ISO:

   @begin{itemize}
   @item The @decl{char_conversion/2} directive and
     @pred{current_char_conversion/2} are not implemented (there is no
     character conversion table), and the @tt{char_conversion} flag is
     always @tt{off}.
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

   The conformance tests are at
   @href{https://github.com/ciao-lang/iso_tests}.
").

:- use_package(iso).
