:- module(ciaoc, [
    main/1
   ], [assertions, hiord, dcg, optparse, nortchecks, datafacts]).

:- doc(title,  "The standalone command-line compiler").
:- doc(author, "The Ciao Development Team").

:- doc(copyright, "
Copyright @copyright{} 1996-2002 Daniel Cabeza/The CLIP Group.

@include{FreeDocLicense.lpdoc}
").

:- doc(module, "@cindex{compiling, from command line}
@cindex{compiler, standalone} @apl{ciaoc} @cite{ciaoc-entcs} is the
Ciao standalone command-line compiler.  @apl{ciaoc} can be used to
create executables or to compile individual files to object code (to
be later linked with other files).  @apl{ciaoc} is specially useful
when working from the command line. Also, it can be called to compile
Ciao programs from other tools such as, e.g., @concept{shell scripts},
@file{Makefile}s, or @concept{project files}. All the capabilities of
@apl{ciaoc} are also available from the interactive top-level shell,
which uses the @apl{ciaoc} modules as its components. 

@section{Introduction to building executables}

An @index{executable} can be built from a single file or from a
collection of inter-related files. In the case of only one file, this
file must define the predicate @pred{main/0} or @pred{main/1}. This
predicate is the one which will be called when the executable is
started. As an example, consider the following file, called
@tt{hello.pl}:

@begin{verbatim}
main :-
     write('Hello world'), 
     nl.
@end{verbatim}

@noindent To compile it from the command line using the @apl{ciaoc}
standalone compiler it suffices to type ``@tt{ciaoc hello}'' (in Win32
you may have to put the complete path to the @file{ciaoc} folder of
the Ciao distribution, where the installation process leaves a
@file{ciaoc.bat} file):

@begin{verbatim}
$ ciaoc hello
@end{verbatim}

@noindent This produces an executable called @tt{hello} in Unix
systems and @tt{hello.cpx} under Win32 systems.  This executable can
then be run in Win32 by double-clicking on it and on Unix systems by
simply typing its name (see @ref{Running executables from the
command line} for how to run executables from the command line in
Win32):

@begin{verbatim}
$ ./hello
Hello world
@end{verbatim}

If the application is composed of several files the process is
identical. Assume @tt{hello.pl} is now:

@begin{verbatim}
:- use_module(aux, [p/1]).

main :-
     p(X),
     write(X), 
     nl.
@end{verbatim}

@noindent
where the file @tt{aux.pl} contains:

@begin{verbatim}
:- module(aux,[p/1]).

p('Hello world').
@end{verbatim}

@noindent This can again be compiled using the @apl{ciaoc} standalone
compiler as before:

@begin{verbatim}
$ ciaoc hello
$ ./hello
Hello world
@end{verbatim}

@noindent The invocation of @tt{ciaoc hello} compiles the file
@tt{hello.pl} and all connected files that may need recompilation --
in this case the file @tt{aux.pl}. Also, if any library files used had
not been compiled previously they would be compiled at this point (See
@ref{Intermediate files in the compilation process}). Also, if, say,
@tt{hello.pl} is changed and recompiled, the object code resulting
from the previous compilation of @tt{aux.pl} will be reused.  This is
all done without any need for @tt{Makefile}s, and considerably
accelerates the development process for large applications. This
process can be observed by selecting the @tt{-v} option when invoking
@tt{ciaoc} (which is equivalent to setting the
@flag{verbose_compilation} Prolog flag to @tt{on} in the top-level
interpreter).

If @pred{main/1} is defined instead of @pred{main/0} then when the
executable is started the argument of @pred{main/1} will be
instantiated to a list of atoms, each one of them corresponding to a
command line option. Consider the file @tt{say.pl}:

@begin{verbatim}
main(Argv) :-
     write_list(Argv), nl.

write_list([]).
write_list([Arg|Args]) :- 
     write(Arg),
     write(' '),
     write_list(Args).
@end{verbatim}

@noindent Compiling this program and running it results in the
following output:

@begin{verbatim}
$ ciaoc say
$ ./say hello dolly
hello dolly 
@end{verbatim}

The name of the generated executable can be controlled with the
@tt{-o} option (See @ref{Usage (ciaoc)}).

@section{Running executables from the command line}
@cindex{executables, how to run} 

As mentioned before, what the @tt{ciaoc} compiler generates and how it
is started varies somewhat from OS to OS.  In general, the product of
compiling an application with @tt{ciaoc} is a file that contains the
bytecode (the product of the compilation) and invokes the
@concept{Ciao engine} on it.

@begin{itemize} 

@item In Unix this is a @em{script} (see the first lines of the file)
      which invokes the ciao engine on this file. To run the generated
      executable from a Unix shell it suffices to type its name at the
      shell command line, as in the examples above.

@item In a Win32 system, the compiler produces a similar file with a
      @tt{.cpx} ending and an additional @tt{.bat} file.

      The Ciao installation process typically makes sure that the
      Windows registry contains the right entries so that @tt{.cpx}
      executables will run upon double-clicking and from a command
      shell (in NT systems).

      The @tt{.bat} files allow running the Ciao executable from any
      other processes (which typically does not use the Windows
      registry).

      Finally, in a system in which Cygwin is installed, executables
      can also be used directly from the @apl{bash} shell command
      line, without any associated @tt{.bat} files, by simply typing
      their name at the @apl{bash} shell command line, in the same way
      as in Unix.

@end{itemize}

Except for a couple of header lines, the contents of executables are
almost identical under different OSs (except for self-contained ones).
The bytecode they contain is architecture-independent.  In fact, it
is possible to create an executable under Unix and run it on Windows
or viceversa, by making only minor modifications (e.g., creating the 
@tt{.bat} file and/or setting environment variables or editing the
start of the file to point to the correct engine location).

@section{Types of executables generated}

@cindex{executables, types}

While the default options used by @apl{ciaoc} are sufficient for
normal use, by selecting other options @apl{ciaoc} can generate
several different types of executables, which offer interesting
tradeoffs among size of the generated executable, portability, and
startup time @cite{ciaoc-entcs}:

@begin{description}

@item{Dynamic executables:} @cindex{executables, dynamic}

  @apl{ciaoc} produces by default @em{dynamic} executables. In this
  case the executable produced is a @concept{platform-independent}
  file which includes in compiled form the files of the program that
  are not in any bundle (e.g., the user's own files) and the modules
  needed to start. Every other module (the Ciao libraries and the
  modules of any registered bundle) is loaded from its compiled form
  when the executable starts, found through its bundle wherever the
  bundle is, so it must have been built (e.g., with @tt{ciao build}).
  The executable checks that each of them has the interface it was
  compiled with, and refuses to start otherwise (exit status 70).  The
  @tt{-d} option also loads the files outside any bundle that way, by
  their absolute path.

  Dynamic loading allows making smaller executables. Such executables
  may be used directly in the same machine in which they were
  compiled, since suitable paths to the location of the libraries will
  be included as default in the executable by @apl{ciaoc} during
  compilation.

  The executable can also be used in another machine, even if the
  architecture and OS are different. The requirement is that the Ciao
  libraries (which will also include the appropriate @concept{Ciao
  engine} for that architecture and OS) be installed in the target
  machine, and that environment variables are set appropriately for
  the executable to be able to find them (see @ref{Environment
  variables used by Ciao executables}). How to do this differs
  slightly from OS to OS.

@item{Static executables:} @cindex{executables, static}

  Selecting the @tt{-s} option @tt{ciaoc} produces a @em{static}
  executable. In this case the executable produced (again a
  @concept{platform-independent} file) will include in it all the
  auxiliary files and any system libraries needed by the
  application. Thus, such an executable is almost complete, needing in
  order to run only the @concept{Ciao engine}, which is
  platform-specific.@footnote{Currently there is an exception to this
  related to libraries which are written in languages other than
  Prolog, as, e.g., C. C files are currently always compiled to
  dynamically loadable object files (@tt{.so} files), and they thus
  need to be included manually in a distribution of an
  application. This will be automated in upcoming versions of the Ciao
  system.} Again, if the executable is run in the same machine in
  which it was compiled then the engine is found automatically. If the
  executable is moved to another machine, the executable only needs
  access to a suitable engine (which can be done by setting the
  appropriate environment variables, see @ref{Environment variables
  used by Ciao executables}).

  This type of compilation produces larger executables, but has the
  advantage that these executables can be installed and run in a
  different machine, with different architecture and OS, even if Ciao
  is not installed on that machine. To install (or distribute) such an
  executable, one only needs to copy the executable file itself and
  the appropriate engine for the target platform (See @ref{Installing
  Ciao})),
  @comment{or Installing Ciao from a Win32 binary distribution and Multiarchitecture installation}
  and to set things so that the executable can find the
  engine. @footnote{It is also possible to produce real standalone
  executables, i.e., executables that do not need to have an engine
  around. However, this is not automated yet, although it is planned
  for an upcoming version of the compiler. In particular, the compiler
  can generate a @tt{.c} file for each @tt{.pl} file. Then all the
  @tt{.c} files can be compiled together into a real executable (the
  engine is added one more element during link time) producing a
  complete executable for a given architecture. The downside of course
  is that such an executable will not be portable to other
  architectures without recompilation.}

@item{Self-contained executables:} @cindex{executables, self-contained} 

  @em{Self-contained} executables are static executables (i.e., this
  option also implies @em{static} compilation) which include a Ciao
  engine along with the bytecode, so they do not depend on an external
  one for their execution.  This is useful to create executables which
  run even if the machine where the program is to be executed does not
  have a Ciao engine installed and/or libraries. The disadvantage is
  that such execuatbles are @concept{platform-dependent} (as well as
  larger than those that simply use an external library).  This type
  of compilation is selected with the @tt{-S}
  option. Cross-compilation is also possible with @tt{-S --target},
  so you can specify the target OS and architecture.
  To be able to use the latter option, it is necessary to have
  installed a @tt{ciaoengine} for the target machine in the Ciao library
  (this requires compiling the engine in that OS/architecture and
  installing it, so that it is available in the library). 

@end{description}

@section{Intermediate files in the compilation process}

Compiling an individual source (i.e., @tt{.pl}) file produces a
@tt{.itf} file and a @tt{.po} file. The @tt{.itf} file contains
information of the @index{modular interface} of the file, such as
information on exported and imported predicates and on the other
modules used by this module. This information is used to know if a
given file should be recompiled at a given point in time and also to
be able to detect more errors statically including undefined
predicates, mismatches on predicate charaterictics across modules,
etc. The @tt{.po} file contains the platform-independent object code
for a file, ready for linking (statically or dynamically).

It is also possible to use @tt{ciaoc} to explicitly generate the
@tt{.po} file for one or more @tt{.pl} files by using the @tt{-c}
option.

If you want to view the WAM instructions of one or more @tt{.pl} files
you can use the @tt{-w} option.  That will generate a @tt{.wam} file
with such instructions in a pretty format per each @tt{.pl} file.

@section{Usage (ciaoc)}

The following provides details on the different command line options
available when invoking @apl{ciaoc}:

@sp{2}

@includefact{usage_message/1}
").

% @item{Active modules:} @cindex{modules, active} 
% 
%   The compiler can also compile (via the @tt{-a} option) a given file
%   into an @index{active module} (see
%   @ref{Active modules (high-level distributed execution)}
%   for a description of this).  

% (currently not used)
%  The Ciao preprocessor, @apl{ciaopp}, is a good example of this: it
%  has many capabilitites but typically only some of them are used in a
%  given session.

% (superseded by bundles)
% @section{Paths used by the compiler during compilation}
% 
% The compiler will look for files mentioned in commands such as
% @decl{use_module/1} or @decl{ensure_loaded/1} in the current
% directory.  Other paths can be added by including them in a file whose
% name is given to @tt{ciaoc} using the @tt{-u} option. This file should
% contain facts of the predicates @pred{file_search_path/2} and
% @pred{library_directory/1} (see the documentation for these predicates
% and also @ref{Customizing path aliases}
% for details).

% ---------------------------------------------------------------------------

:- use_module(engine(internals),        ['$bootversion'/0,
    po_filename/2, itf_filename/2, asr_filename/2, ast_filename/2,
    docdecl_filename/2]).
:- use_module(engine(stream_basic),     [fixed_absolute_file_name/3, flush_output/1]).
:- use_module(engine(io_basic),         [display/2, nl/1]).
:- use_module(library(system),          [file_exists/1, delete_file/1]).
:- use_module(library(lists),           [append/3]).
:- use_module(library(stream_utils),    [get_line/1]).
:- use_module(engine(system_info), [get_platform/1]).
:- use_module(library(libpaths),        [get_alias_path/0]).
:- use_module(library(compiler),        [make_po/1, make_po_batch/1, make_wam/1, use_module/3]).
:- use_module(library(compiler/c_itf), [opt_suffix/2, default_package/1]).
:- use_module(library(read_from_string), [read_from_atom/2]).
:- use_module(library(compiler/global_module_options)).

:- use_module(library(compiler/exemaker), [make_exec/2, make_archive/2, make_car/2, dynamic_all/0]).

:- use_module(engine(runtime_control), [set_prolog_flag/2, current_prolog_flag/2]).

% ---------------------------------------------------------------------------

:- multifile library_directory/1.
:- dynamic(library_directory/1). % (just declaration, dynamic not needed in this module)

:- use_module(library(ctrlcclean), [ctrlcclean/0]).

% The compilation modules linked in ciaoc
:- include(library(compiler/basic_compilation_modules)).

main(Args) :-
    intercept((get_alias_path, parse_args(Args)),
        compilation_error,
        % (ctrlcclean/0: the temporary files of the output being written)
        (ctrlcclean, halt(1))).

% ---------------------------------------------------------------------------
% Simple options, flag based options, and default action
%
%   :- simple_option(Option, Action, Help, Terminates, Args0, Args).
%   NOTE: simple_option/6 is expanded as exec_simple_option/4.
%   :- default_action(Action, Args). % (run if no 'finished' option is left)
%   :- flag_based_option(FlagName, FlagValue, Option, Help).
%   NOTE: flag_based_option/4 is expanded as flag_option/3.
%
% ---------------------------------------------------------------------------

:- default_action(run_ciaoc(Args), Args).

:- data output_kind/1.
:- data absmach/1.
:- data native_target/1.
:- data native_debug_level/1.
:- data absmach_opts/1.
:- data car_emit/1.
:- data output_file/1.
:- data read_stdin/0.

% TODO: Flags domain duplicated here (see flag problem in */Manifest/*.hooks.pl)
% TODO: Some flags here are global options that cannot be safely selected on a module bases

:- option_section("General").
:- simple_option(['-h', '--help'],
    usage,
    "Show this help.",
    finished, Args, Args).
%
:- simple_option('-o',
    set_fact(output_file(OutputName)),
    "<File> Specify output file name.",
    continue, [OutputName|Args], Args).
%
:- flag_based_option(verbose_compilation, on, '-v',
    "Verbose mode.").
%
:- simple_option('-L',
    asserta_fact(library_directory(Dir)),
    "<LibDir> Look for libraries also in the LibDir directory.",
    continue, [Dir|Args], Args).
%
:- simple_option('-u',
    use_module(CFile, all, c_itf),
    "<File> Use File for compilation, often used to include LibDir paths, etc.",
    continue, [CFile|Args], Args).

:- option_section("General (advanced)").
:- simple_option('-op',
    opt_suffix(_, Suff),
    "<Suffix> Use Suffix as the suffix for optimized (or otherwise tuned) code.",
    continue, [Suff|Args], Args).
%
:- simple_option('-ac',
    ( read_from_atom(P0, P),
      glbmod_add_package(_, P) ),
    "<Packages> Use Packages for compiling all modules.",
    continue, [P0|Args], Args).
%
:- simple_option('-acm',
    ( read_from_atom(P0, P),
      glbmod_add_package(M, P) ),
    "<Module> <Packages> Use the given Packages (term) for compiling Module.",
    continue, [M, P0|Args], Args).
%
% TODO: Is this necessary?
:- flag_based_option(use_global_module_options, no, '-np',
    "Ignore global module options.").
%
:- flag_based_option(check_libraries, on, '-x',
%    "Incremental compilation in the Ciao standard library (for developers).").
    "Check for changes also in the Ciao standard library during incremental  \n\t"||
    "compilation (for developers).").
%
:- flag_based_option(itf_format, r, '-ri',
    "Generate human-readable .itf files.").
%
:- simple_option('--iso',
    set_fact(default_package(library(default_iso))),
    "ISO-Prolog (the iso package) for user files and modules declared with module/2.",
    continue, Args, Args).
%
:- simple_option('--iso-strict',
    set_fact(default_package(library(default_iso_strict))),
    "Strict ISO-Prolog (the iso_strict package, work in progress) for user\n\t" ||
    "files and modules declared with module/2.",
    continue, Args, Args).
%
:- simple_option('--static-comp-modules',
    set_prolog_flag(compilation_modules, static),
    "Refuse compilation modules that are not linked in ciaoc\n\t" ||
    "(the ciaocs of the boot load nothing from the sources).",
    continue, Args, Args).

:- option_section("Modules").
:- simple_option('-c',
    set_fact(output_kind(po)),
    "Generate .po objects for the input modules.",
    continue, Args, Args).
%
:- simple_option('--clean',
    set_fact(output_kind(clean)),
    "Delete the compilation outputs (.po, .itf, .asr, .ast, .docdecl) of \n\t" ||
    "the input modules.",
    continue, Args, Args).

:- option_section("Modules (advanced)").
:- simple_option('-w',
    set_fact(output_kind(wam)),
    "Generate .wam files (WAM code) for the input modules.",
    continue, Args, Args).
%
:- simple_option('--stdin',
    ( set_fact(read_stdin), read_input_files(Files), append(Args0, Files, Args) ),
    "Read more input files from the standard input, one per line; with -c, \n\t" ||
    "write the name of each one to the standard output when it is processed.",
    continue, Args0, Args).

:- option_section("Executables, libraries and archives").
% NOTE: -e is redundant since it is already the default value -- EMM
% :- flag_based_option(executables, eagerload, '-e',
% "make executable with eager load of dynamic files at startup (default).").
:- flag_based_option(executables, static, '-s',
    "Make a static executable (otherwise dynamic files are not included).").
%
:- simple_option('-S',
    ( set_prolog_flag(executables, static),
      get_platform(EngCfg),
      set_prolog_flag(exec_prefix, engine),
      set_prolog_flag(exec_target, EngCfg) ),
    "Make standalone executable, with the engine of its abstract\n\t" ||
    "machine (see --absmach; --target, --debug-level for its native\n\t" ||
    "build), implies -s.",
    continue, Args, Args).
%
:- simple_option('--target',
    set_fact(native_target(Target)),
    "<Target> The target of the native build of the engine, <arch>-<os>\n\t" ||
    "(e.g., x86_64-linux, wasm32-emscripten), or host (default: that of\n\t" ||
    "the running engine).",
    continue, [Target|Args], Args).

:- option_section("Executables, libraries and archives (advanced)").
:- simple_option('-d',
    set_fact(dynamic_all),
    "Also load the modules outside any bundle from their .po when the\n\t" ||
    "executable starts (by absolute path).",
    continue, Args, Args).
%
:- flag_based_option(exec_prefix, none, '--no-header',
    "Do not add an exec header to executables (run them as \n\t" ||
    "'ciaoengine ARGS -C -b Exec').").
%
:- simple_option('--foreign-libdir',
    set_prolog_flag(foreign_libdir, Dir),
    "<Dir> The foreign libraries of the modules included in the executable,\n\t" ||
    "and what they need, are copied into Dir, relative to the directory of\n\t" ||
    "the executable, and loaded from there (default: lib).",
    continue, [Dir|Args], Args).
%
:- simple_option('--system-libs',
    set_prolog_flag(system_libs, How),
    "<How> The shared libraries of the system that the foreign libraries\n\t" ||
    "need (not built by Ciao):\n\t" ||
    "  refer (default): left where they are (-s and -S list them)\n\t" ||
    "  copy: copied into --foreign-libdir and relocated, as ours, except\n\t" ||
    "    the base libraries of the OS (not with a linked -S or --lib)",
    continue, [How|Args], Args).
%
:- simple_option('--po-embed',
    set_prolog_flag(exec_po_embed, Method),
    "<Method> How -S embeds the bytecode in the executable:\n\t" ||
    "  section (default): as a section, linked with the engine library;\n\t" ||
    "    needs the C toolchain; the foreign code is linked in (no shared\n\t" ||
    "    libraries next to it); can be signed on macOS\n\t" ||
    "  tail: appended to a copy of the engine executable; needs no C\n\t" ||
    "    toolchain; the foreign code stays in shared libraries (in\n\t" ||
    "    --foreign-libdir); cannot be signed on macOS\n\t" ||
    "(for another platform or engine: always tail)",
    continue, [Method|Args], Args).
%
:- simple_option('--lib',
    set_prolog_flag(exec_lib, Kind),
    "<Kind> Make a library (static or shared) to embed in C programs\n\t" ||
    "instead of an executable: with its bytecode, its foreign code, a\n\t" ||
    "header and a pkg-config file (with -S, also the engine).",
    continue, [Kind|Args], Args).
%
:- simple_option('--archive',
    set_fact(output_kind(archive)),
    "Make a bytecode archive (-o) of the input modules and those they use,\n\t" ||
    "with no main, for executables that include it instead of those\n\t" ||
    "modules (they must be in bundles, with no foreign code).",
    continue, Args, Args).
%
:- simple_option('--debug-level',
    set_fact(native_debug_level(Level)),
    "<Level> The debug level of the native build of the engine:\n\t" ||
    "nodebug (default), debug, profile, profile-debug, paranoid-debug.",
    continue, [Level|Args], Args).
%
:- simple_option('--car',
    set_fact(output_kind(car)),
    "Make a C+bytecode archive (a car; -o, default <input>.car): a\n\t" ||
    "directory with the C and the bytecode of a program or an engine,\n\t" ||
    "and the intermediate results of their build.  It is used to build\n\t" ||
    "executables and engines natively, and (--emit c) to give their C.\n\t" ||
    "Its engine is the one its modules define, if one does, else that\n\t" ||
    "of --absmach.",
    continue, Args, Args).
%
:- simple_option('--emit',
    set_fact(car_emit(What)),
    "<What> With --car, what to make: c, only the generated C and the\n\t" ||
    "boot archive (and the program, if any), with no native build of\n\t" ||
    "the engine (by default it is compiled, see --target).",
    continue, [What|Args], Args).
%
:- simple_option('--car-clean',
    set_fact(output_kind(car_clean)),
    "<CarDir> (the input) Clean the car: the objects and configuration\n\t" ||
    "of each engine configuration, its generated C.",
    continue, Args, Args).

:- option_section("Code generation").
:- simple_option('--absmach',
    set_fact(absmach(Absmach)),
    "<Absmach> The abstract machine used for the compilation: an engine\n\t" ||
    "name or the directory of an engine car (default: this build's).\n\t" ||
    "It gives the engine that -S embeds and the engine part of --car.",
    continue, [Absmach|Args], Args).
%
:- flag_based_option(runtime_checks, yes, '-rc',
    "Generate code with runtime checks; requires reading assertions.").

:- option_section("Code generation (advanced)").
:- simple_option('--absmach-opts',
    set_fact(absmach_opts(Opts)),
    "<Opts> With --car, the options of the abstract machine for the\n\t" ||
    "native build of the engine it defines (so not with --emit c), a\n\t" ||
    "list of C defines (e.g., ['BIG_ARITY=0']; default: []).",
    continue, [Opts|Args], Args).
%
:- flag_based_option(rtchecks_trust, no, [],
    "Disable rtchecks for trust assertions.").
%
:- flag_based_option(rtchecks_entry, no, [],
    "Disable rtchecks for entry assertions.").
%
:- flag_based_option(rtchecks_exit, no, [],
    "Disable rtchecks for exit assertions.").
%
:- flag_based_option(rtchecks_test, yes, [],
    "Enable rtchecks for test assertions (for debugging \n\t"||
    "purposes only, unittest library is recommended).").
%
:- flag_based_option(rtchecks_level, exports, [],
    "Use rtchecks only for external calls of the exported predicates.").
%
:- flag_based_option(rtchecks_asrloc, no, [],
    "Do not use assertion locators in the error messages.").
%
:- flag_based_option(rtchecks_predloc, no, [],
    "Do not use predicate locators in the error messages.").
%
:- flag_based_option(rtchecks_namefmt, short, [],
    "Show the name of predicates and properties in a reduced format.").
%
:- flag_based_option(rtchecks_callloc, no, [],
    "Do not show the stack of predicates that caused the failure.").
%
:- flag_based_option(rtchecks_callloc, literal, [],
    "Show the stack of predicates that caused the failure. Instrument it \n\t"||
    "in the literal. This mode provides more information, because reports \n\t"||
    "also the literal in the body of the predicate.").

% ---------------------------------------------------------------------------

verbose_version :-
    current_prolog_flag(verbose_compilation, on), !,
    '$bootversion'.
verbose_version.

run_ciaoc(Args) :-
    verbose_version,
    ( output_file(OutputName) -> true
    ; OutputName = _ % (fill it later)
    ),
    ( output_kind(po) ->
        % TODO: OutputName is ignored, show warning if nonvar?
        ( Args = [_], \+ read_stdin -> make_po(Args)
        ; make_po_batch_all(Args)
        )
    ; output_kind(clean) ->
        clean_mods(Args)
    ; output_kind(wam) ->
        make_wam(Args) % TODO: OutputName is ignored, show warning if nonvar?
    ; output_kind(archive) ->
        make_archive(Args, OutputName)
    ; output_kind(car) ->
        ( absmach(Engine) -> true ; Engine = '' ),
        car_cfg(Cfg),
        car_absmach_opts(Cfg, EngOpts),
        car_what(Args, OutputName, Engine, Cfg, EngOpts, Dir, What),
        make_car(Dir, What)
    ; output_kind(car_clean) ->
        car_clean_what(Args, Dir, What),
        make_car(Dir, What)
    ; % (default)
      exec_engine,
      make_exec(Args, OutputName)
    ).

% The abstract machine of the executable, by --absmach, --target,
% --debug-level (checked); with -S, its engine, one compiled already
% (see exec_prefix/1 in exemaker); without -S the executable runs the
% engine found at run time
exec_engine :-
    ( given_target -> target_cfg(cfg(Cfg, _, _, _)) ; true ),
    ( current_prolog_flag(exec_prefix, engine) ->
        ( nonvar(Cfg) -> set_prolog_flag(exec_target, Cfg) ; true ),
        ( absmach(Engine) ->
            engine_car(Engine, Dir),
            set_prolog_flag(exec_engine_dir, Dir)
        ; true
        )
    ; true
    ).

% (--car) the engine configuration to compile (see nativelink__car):
% none ('') with --emit c, else that of --target and --debug-level
car_cfg(Cfg) :-
    ( car_emit(What) ->
        ( What \== c ->
            message(error, ['--emit: unknown output ', What, ' (c)']),
            fail
        ; given_target ->
            message(error, ['--emit c makes no native build: no --target, --debug-level']),
            fail
        ; Cfg = ''
        )
    ; target_cfg(Cfg)
    ).

given_target :- ( native_target(_) ; native_debug_level(_) ), !.

% cfg(Name, OS, Arch, Given): the configuration of --target (default
% host) and --debug-level (default nodebug); Given is yes if either
% was given
target_cfg(cfg(Name, OS, Arch, Given)) :-
    ( native_target(Target) -> true ; Target = host ),
    ( native_debug_level(Level) -> true ; Level = nodebug ),
    ( given_target -> Given = yes ; Given = no ),
    ( target_values(Target, OS, Arch) -> true
    ; known_targets(Ts),
      message(error, ['--target: unknown target ', Target, ' (host, or one of ', Ts, ')']),
      fail
    ),
    ( debug_level(Level) -> true
    ; findall(L, debug_level(L), Ls),
      message(error, ['--debug-level: unknown level ', Level, ' (', Ls, ')']),
      fail
    ),
    cfg_name(OS, Arch, Level, Name).

:- use_module(library(compiler/nativelink/eng_defs),
    [target_values/3, known_targets/1, debug_level/1, cfg_name/4]).
:- use_module(library(aggregates), [findall/3]).

% (--absmach-opts) the options of the engine EngOpts (see
% nativelink__car): cdefs(Ds), Ds the C defines of the absmach options
% (default: none)
car_absmach_opts(Cfg, EngOpts) :-
    ( absmach_opts(A) ->
        ( Cfg == '' ->
            message(error, ['--absmach-opts configure a native build: not with --emit c']),
            fail
        ; catch(read_from_atom(A, Ds), _, fail), is_list_term(Ds) ->
            EngOpts = [cdefs(Ds)]
        ; message(error, ['--absmach-opts: not a list: ', A]),
          fail
        )
    ; EngOpts = []
    ).

is_list_term(L) :- nonvar(L), ( L = [] -> true ; L = [_|T], is_list_term(T) ).

% (--car-clean) What = clean for the car Dir, the input (see
% nativelink__car)
car_clean_what([Dir0], Dir, clean) :- !,
    fixed_absolute_file_name(Dir0, '.', Dir).
car_clean_what(_, _, _) :-
    message(error, ['--car-clean takes one car directory']),
    fail.

% Dir (default <File without .pl>.car): the car of File, What =
% car(File, EngCar, Cfg, EngOpts) (see nativelink__car), EngCar the engine
% car Engine, given(Dir) (a name of an engine of this build, or a
% directory) or default(Dir) (the engine of this build, for '')
car_what([File], Dir0, Engine, Cfg, EngOpts, Dir, car(File, EngCar, Cfg, EngOpts)) :- !,
    ( nonvar(Dir0) -> true
    ; ( atom_concat(Base, '.pl', File) -> true ; Base = File ),
      atom_concat(Base, '.car', Dir0)
    ),
    % (absolute: the compiler runs in the directory of each module it
    % compiles, and emugen writes in the car then)
    fixed_absolute_file_name(Dir0, '.', Dir),
    engine_car(Engine, EngDir),
    ( Engine == '' -> EngCar = default(EngDir) ; EngCar = given(EngDir) ).
car_what(_, _, _, _, _, _, _) :-
    message(error, ['--car takes one file']),
    fail.

% (the directory of the engine car Engine: a name has no '/')
engine_car('', Dir) :- !,
    get_engine_base_dir(Dir).
engine_car(Engine, Dir) :- atom_codes(Engine, Cs), member(0'/, Cs), !,
    Dir = Engine.
engine_car(Name, Dir) :-
    get_engine_base_dir(Name, Dir).

:- use_module(library(compiler/nativelink/eng_defs), [get_engine_base_dir/1, get_engine_base_dir/2]).
:- use_module(library(lists), [member/2]).
:- use_module(engine(messages_basic), [message/2]).

:- data batch_error/0.

% All in one compiler session; a module with errors does not stop the
% others (exit status 1 at the end)
make_po_batch_all(Files) :-
    retractall_fact(batch_error),
    intercept(make_po_batch(Files),
        compilation_error,
        set_fact(batch_error)),
    ( batch_error -> halt(1) ; true ).

% (all of them before compiling, see --stdin)
read_input_files(Files) :-
    get_line(Line),
    ( Line = end_of_file -> Files = []
    ; Line = [] -> read_input_files(Files)
    ; atom_codes(File, Line), Files = [File|Files0],
      read_input_files(Files0)
    ).

% (for the progress of the caller, see --stdin: the name of each module
% when its compilation to .po starts, not of the modules that the
% compiler loads for itself)
:- multifile c_itf_event/3.
c_itf_event(compile, po, File) :- read_stdin, !,
    display(user_output, File), nl(user_output), flush_output(user_output).

% Delete the compilation outputs of Files, wherever this process
% locates them (e.g., build/cache)
clean_mods([]).
clean_mods([File|Files]) :- clean_mod(File), clean_mods(Files).

clean_mod(File) :-
    fixed_absolute_file_name(File, '.', AbsFile),
    ( atom_concat(Base, '.pl', AbsFile) -> true ; Base = AbsFile ),
    ( output_filename(Base, Name),
      file_exists(Name),
        delete_file(Name),
        fail
    ; true
    ).

output_filename(Base, Name) :- po_filename(Base, Name).
output_filename(Base, Name) :- itf_filename(Base, Name).
output_filename(Base, Name) :- asr_filename(Base, Name).
output_filename(Base, Name) :- ast_filename(Base, Name).
output_filename(Base, Name) :- docdecl_filename(Base, Name).

% ---------------------------------------------------------------------------
% NOTE: base_message/2 is expanded as usage/0 and collects the help
% for each option

:- base_message('$bootversion', "\

ciaoc [Opts] <Files>

Compile the listed files. If there is more than one file, the first
one is considered the main module (it must include the main predicate
when creating an executable).

The default extension for files is '.pl'.
").
