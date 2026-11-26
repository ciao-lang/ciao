:- use_package(assertions).
:- doc(nodoc,assertions).
:- doc(nodoc,assertions_basic).

:- doc(title,"Emulator description language").

:- doc(author, "Jose F. Morales").

:- doc(module,"This package implements a reduced version of the
   emulator generator and emulator description language described in
   @cite{jfran-phd,morales09:improlog-tr}.

   The package is used to describe parts of the Ciao bytecode engine in
   Prolog syntax and generate low-level C files from that description.
   In the current tree it is used by the engine definition module
   @tt{core/engine/ciaoengine.pl}, which includes
   @tt{core/engine/ciaoengine_common.pl} and
   @tt{core/engine/absmach_def.pl}. The generated files include the
   instruction definitions, the WAM loop implementation, and auxiliary
   engine metadata.

   @section{How it is enabled}

   A module enables the language with:

@begin{verbatim}
:- use_package(compiler/emugen).
@end{verbatim}

   or by listing the package in the module declaration:

@begin{verbatim}
:- module(..., ..., [compiler/emugen]).
@end{verbatim}

   The package installs a sentence translation. During compilation it
   collects declarations and grammar-style rules. When the end of the
   source file is reached, the translator emits the requested generated
   files into the engine build directory.

   @section{Main declarations and rules}

   The current implementation recognizes the following kinds of source
   forms:

   @begin{itemize}
   @item @tt{:- native_export(Item, File).}

   Declares a generated output. In the engine build this is used for
   outputs such as @tt{instrdefs.h}, @tt{wamloop.c}, and
   @tt{absmachdef.h}.

   @item @tt{:- ftype_def(FType, Id, Format).}

   Declares instruction field encodings used by the abstract machine
   specification.

   @item @tt{:- rkind(Spec, [grammar]).}

   Declares a rule as part of the code-generation grammar.

   @item @tt{Head => Body.}

   Defines a grammar or transformation rule in the emulator description
   language. The engine abstract machine definition uses this notation
   extensively to emit C syntax, instruction dispatch code, and support
   tables.

   @item @tt{:- '$native_include_c_source'(...).}

   Declares a C source file that becomes part of the engine build
   together with the generated code (its headers are found in the
   @tt{ciao/} subdirectory of the engine source directory).

   @item @tt{:- engine_opts(Opts).} and @tt{:- engine_stubmain(File).}

   Record engine-specific build options (see @lib{eng_defs}; written
   in the car, @tt{src/eng_opts.pl}, for its native build) and the stub
   main file.
   @end{itemize}

   @section{Workflow}

   In the current implementation the workflow is:

   @begin{enumerate}
   @item compile a module using @tt{compiler/emugen},
   @item collect declarations, facts, and @tt{=>} rules,
   @item solve the requested code-generation items, and
   @item write the generated C artifacts to the engine build directory.
   @end{enumerate}

   The generated files are not intended to be edited manually; they are
   regenerated from the emulator specification as part of the engine
   build process.").
