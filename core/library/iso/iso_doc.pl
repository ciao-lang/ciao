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

   The known differences from ISO are of two kinds.  Differences by
   design are not planned to change in these packages (the strict
   mode may remove some of them):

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
   @item The flag @tt{double_quotes} has one more value, @tt{string}
     (experimental), besides @tt{codes}, @tt{chars} and @tt{atom}.
     ISO asks for a domain error.
   @end{itemize}

   Pending differences may be fixed in future versions:

   @begin{itemize}
   @item Streams made by other libraries (pipes, sockets, memory
     streams) are text streams that also allow byte input/output (see
     @lib{stream_basic}).
   @item @pred{compare/3} fails for an order that is not @tt{<},
     @tt{=} or @tt{>} (ISO: @tt{domain_error(order, O)}),
     @pred{keysort/2} raises @tt{type_error(keylist, L)} for a list
     element that is not a pair (ISO: @tt{type_error(pair, E)}), and
     @pred{term_variables/2} fails for a second argument that is not a
     list (ISO: @tt{type_error(list, L)}).
   @end{itemize}

   @section{Modules and the standard}

   ISO/IEC 13211-1 has no modules: a program is a single database of
   procedures.  In Ciao, a goal in a module refers to a predicate of
   that module or to one that it imports, and the reference is
   resolved when the module is compiled, not when the goal runs.  A
   qualified goal @tt{M:G} refers to a predicate that module @tt{M}
   exports, and @tt{M} must be imported.

   A goal that refers to a predicate that is not defined, or not
   imported, is not an error when the module is compiled: as the
   standard asks, the goal does what the flag @tt{unknown} says when it
   runs (by default, an @tt{existence_error(procedure, Name/Arity)}),
   and nothing happens if it never runs.  Such a goal without a
   qualification refers to a predicate of its own module, so it runs
   the clauses that are added to the module at run time (e.g., by
   @pred{assertz/1}).  This holds for goals in clause bodies and in the
   arguments of meta-predicates (e.g., @tt{abolish(foo/2)} or
   @tt{predicate_property(foo, P)}).

   The packages @lib{iso} and @lib{iso_strict} get this by setting the
   flag @flag{unresolved_preds} to @tt{silent} (in other modules such
   a goal is an error by default, see @ref{The module system}).

   @section{Implementation-defined features}

   The standard (ISO/IEC 13211-1, see also @cite{iso-prolog}) leaves
   some features to each implementation, and asks it to document them.
   They are listed below, each with the number of the clause of the
   standard that defines it.

   @begin{description}
   @item{6.5 Processor character set} The Unicode code points that are
     not surrogates (0 to 0x10FFFF, 0 included), encoded in text
     streams as UTF-8; a byte that is not valid UTF-8 is read as the
     code 0xDC00 plus the byte, and written back as that byte.  Beyond
     ASCII, characters are classified by their Unicode properties (the
     version is given by the flag @tt{unicode_syntax_version}; see
     @ref{Unicode source code}): letters that may start an identifier
     (XID_Start) are capital letters if their category is Lu and small
     letters otherwise; other identifier characters (XID_Continue, and
     the super- and subscript digits, e.g., @tt{²}) only continue a
     name; symbols and punctuation (categories Sm, Sc, Sk, So, Pc, Pd,
     Po) are solo characters; the pairs of opening and closing
     punctuation (Ps, Pe) are brackets, as curly brackets, and those of
     initial and final punctuation (Pi, Pf) are quotes around a text,
     as double quotes (e.g., @tt{«a»} is @tt{'«»'(T)}, with @tt{T} as
     for @tt{\"a\"}); the layout
     characters are those of Pattern_White_Space; the rest are
     invalid.
   @item{6.6 Collating sequence} The order of the code points.
   @item{7.1.2.2 Character codes} The code of a character is its code
     point.
   @item{7.4.2.4 op/3 directive} The operator is defined for the rest
     of the module (or user file) where the directive is, not for the
     modules that import it; it is also defined, for every module,
     when the module is loaded, so that reading and writing terms at
     run time use it.
   @item{7.4.2.6 initialization/1 directive} The goals run when the
     module or file is loaded (in an executable, before
     @pred{main/0,1}), in the order of the directives.
   @item{7.4.2.7 include/1, 7.4.2.8 ensure_loaded/1 directives} The
     argument is a file name, relative to the directory of the file
     that has the directive, with or without the @tt{.pl} suffix, or a
     path alias such as @tt{library(Name)}.  In a module,
     @decl{ensure_loaded/1} loads the file into the @tt{user} module,
     whose predicates the module does not see.
   @item{7.10.1 Sources and sinks} A file name: an atom, relative to
     the working directory (path aliases such as @tt{library(Name)}
     are not accepted, and a name with the character code 0 is a
     domain error).
   @item{7.10.2.6 Text streams} No characters are inserted, removed or
     converted: @pred{nl/0,1} writes the character code 10, and a
     carriage return is read as a character of its own.
   @item{7.10.2.8 Stream positions} Files can be repositioned; the
     standard streams cannot.  A position is an opaque term, as given
     by @pred{stream_property/2}.
   @item{7.10.2.9 End position of a stream} A stream is at its end
     (@tt{end_of_stream(at)}) once a read or a peek has seen the end;
     e.g., @pred{at_end_of_stream/0,1} peeks.
   @item{7.10.2.11 Stream options} The defaults are @tt{type(text)},
     @tt{eof_action(error)} and @tt{reposition(true)} for files, and
     @tt{eof_action(reset)} for the standard streams.  For more
     options see @pred{open/4}.
   @item{7.10.2.13 Stream properties} @tt{file_name(F)} gives the
     absolute name of the file.  For more properties see
     @pred{stream_property/2}.
   @item{7.11 Flags} @tt{bounded} is @tt{false} (integers are
     unbounded), so @tt{max_integer} and @tt{min_integer} have no
     value (@pred{current_prolog_flag/2} fails for them);
     @tt{integer_rounding_function} is @tt{toward_zero};
     @tt{max_arity} is 134217727 (255 on 32-bit systems), and
     @tt{max_procedure_arity} (not in ISO), the largest arity of a
     predicate, is 255; @tt{char_conversion} is @tt{off}; @tt{debug}
     is @tt{off} (setting it has no effect, see the debugger);
     @tt{unknown} is @tt{error}; @tt{double_quotes} is @tt{codes}.
     For more flags see @pred{set_prolog_flag/2}.
   @item{7.12 Errors} The second argument of @tt{error(E, Context)} is
     the culprit predicate indicator, possibly qualified with its
     module, and the number of the culprit argument, as
     @tt{Name/Arity-N} (e.g., @tt{'atomic_basic:atom_length'/2-1}).
     For syntax errors, the argument of @tt{syntax_error/1} holds the
     location and the tokens read.
   @item{8.15.4 call/N} The goal that @pred{call/N} builds may have at
     most @tt{max_procedure_arity} (255) arguments.
   @item{8.17.3, 8.17.4 halt/0,1} Ends the process, with the given exit
     status (0 for @pred{halt/0}; the operating system keeps its
     lowest 8 bits).
   @item{9 Evaluable functors} Integers are unbounded, so
     @tt{int_overflow} does not occur.  Floating point overflow gives
     an infinity, underflow gives 0.0 or a denormalized number, and an
     undefined result (e.g., @tt{0/0.0} or @tt{sqrt(-1)}) gives NaN
     (see the known differences).  Integer division by zero (@tt{//},
     @tt{mod}, @tt{rem}) is @tt{evaluation_error(zero_divisor)};
     @tt{/} always gives a float, so @tt{1/0} is an infinity.
     @tt{min/2} and @tt{max/2} with an integer and a float that
     compare equal give the float.  A comparison of an integer and a
     float converts the integer to a float.  The bitwise operations
     act on unbounded two's complement integers.
   @end{description}

   The conformance tests are at
   @href{https://github.com/ciao-lang/iso_tests}.
").

:- use_package(iso).
