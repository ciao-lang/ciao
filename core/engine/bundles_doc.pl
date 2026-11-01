:- use_package(assertions).
:- doc(filetype, documentation).

:- doc(title, "Bundles and workspaces").

:- doc(author,"Jose F. Morales").
:- doc(author,"The Ciao Development Team").

:- doc(summary, "Bundles extend the modularity of Ciao to include an
   additional abstraction layer that divides large programs into sets
   of modules.").

:- doc(module, "In the same way that modules can be seen as collections 
of predicates, Ciao @concept{bundle}s define collections of
modules. The visibility of bundles is determined by
@concept{workspace}s. A workspace is a directory that may contain
bundles, each of them in a separate directory with the same name
declared on its manifest. See @ref{Bundle management} for details
about creating and managing bundles.

@section{Bundles}

Bundles are usually organized as follows:

@begin{verbatim}
Manifest/        Metadata
cmds/            Modules implementing main/{0,1} (for CLI tools)
{src,lib,...}/   Source code (modules, packages, included files, etc.)
@end{verbatim}

Bundles include some @em{metadata} describing versions, dependencies,
(relative) @concept{path alias}es, entry points for manuals and
commands, additional pre-build, build, and installation rules,
etc. This metadata is separated from the actual code into a single 
@tt{Manifest.pl} file at the root of the bundle, or inside the
@tt{Manifest/} directory. A typical @tt{Manifest.pl} file has the 
following form:

@begin{verbatim}
:- bundle(<Name>).
version(<Version>).
depends([Dep1, ..., DepN]).
alias_paths([
    <Alias1> = <RelPath1>,
    ...
    <AliasN> = <RelPathN>
]).
lib(<RelPath>).
cmd(<CmdName>, [main=<RelPathMainMod>, ...]).
manual(<ManName>, [main=<RelPathDocCfg>, ...]).
readme(<OutName>, [main=<RelPathSrc>, ...]).
@end{verbatim}

where:
@begin{itemize}
@item @tt{version/1} specifies the bundle version.
@item @tt{depends/1} declares dependencies with other bundles.
@item @tt{alias_paths/1} declares @concept{path alias}es.
@item (multiple) @tt{lib/1} declares directories containing compilable modules.
@item (multiple) @tt{cmd/2} declares entry points for commands (executables).
@item (multiple) @tt{manual/2} declares entry points for manuals.
@item (multiple) @tt{readme/2} declares generated readme files.
@end{itemize}

@bf{Versioning:} Versions are specified as atoms (see
@lib{version_strings}) of the form @tt{'X.Y.Z'}, where @tt{X}, @tt{Y},
and @tt{Z} are non-negative integers, and an optional @tt{-Prerelease}
suffix. Omitted version numbers are assumed to be 0. Dependencies may
include version constraints, e.g., @tt{core-[version>='1.15']} (see
@pred{version_compare/3} for the definition of the comparison).

@begin{note}
Currently the system supports only one version of a bundle
at the same time. If two versions need to coexist at the same time,
the bundles must be renamed (e.g. @tt{bndv1}, @tt{bndv2}).
@end{note}

@begin{note}
@bf{Additional build rules:} Although the Ciao compiler is incremental
and performs the compilation on demand, some components may require
configuration steps and pre-building. For example, this is often the
case for bindings to foreign third-party libraries. Currently these
rules must be written in a @em{lower-level} module
@tt{Manifest/<bundle>.hooks.pl}.
@end{note}

@section{Workspaces}

A workspace directory looks like:
@begin{verbatim}
build/           (Generated automatically)
<bundle1>/
...
<bundleN>/
@end{verbatim}

The bundles that are visible are those of two kinds of workspaces:

@begin{itemize}
@item the Ciao root, which contains the system bundles (@tt{core},
  @tt{builder}, ...); Ciao executables locate it from their own
  location, so no variable needs to be set (@tt{CIAOROOT} can
  override it);
@item the user workspaces given in @tt{CIAOPATH} (a colon-separated
  list, @tt{~/.ciao} by default); the first one is where @tt{ciao get}
  downloads new bundles.
@end{itemize}

Within a workspace @tt{W}, bundle @tt{B} is:

@begin{itemize}
@item @tt{W/bndls/B}, when @tt{W/bndls} is a bundle catalog (see
  below);
@item @tt{W/B}, otherwise.
@end{itemize}

A bundle can also be a workspace by itself: a directory @tt{B/.wksp}
makes @tt{B} a workspace with the single bundle @tt{B} and its outputs
under @tt{B/.wksp/}.

Each workspace directory contains a @tt{build/} directory with
intermediate and final results of compilation (@tt{build/bin/}) and
documentation generation (@tt{build/doc/}). Compilation is
out-of-tree: all the outputs of the bundles of a workspace, including
the intermediate compiler output, are kept there, never next to the
sources (see @ref{Layout of the build directory}).

A built workspace (or a whole Ciao root) does not depend on its
location: it can be moved or copied, and it keeps working without
rebuilding.

@bf{Bundle catalogs:} workspaces may contain directories holding
bundles. Such directories must be marked with an empty
@tt{BUNDLE_CATALOG} file (only @tt{bndls/} at the top of a workspace
is used as a catalog; other catalogs are ignored with a warning). In
that case, bundles are visible only if they are marked with an empty
@tt{ACTIVATE} file. This mecanism is useful to implement catalogs of
bundles.

@section{Bundle hooks}

@begin{note}
This is advanced usage: most bundles are described by their manifest
alone, and they do not need hooks.
@end{note}

The manifest declares what a bundle contains (modules, commands,
manuals). A bundle whose build needs more than that defines it in
Prolog, in the @em{hooks} module @tt{Manifest/<bundle>.hooks.pl}.
Typical cases are configuration flags, engines and other C code,
bindings to third-party libraries, and custom steps. The module uses
the @tt{ciaobld(bundlehooks)} package:

@begin{verbatim}
:- module(_, [], [ciaobld(bundlehooks)]).
@end{verbatim}

Hooks are clauses of @tt{'$builder_hook'/1}. A hook
@tt{'$builder_hook'(H)} applies to the bundle, and
@tt{'$builder_hook'(I:H)} to its item @tt{I}; a hook can have a body
(@tt{'$builder_hook'(H) :- Body}), which is run when the builder uses
it. The hooks module can also declare configuration flags and
third-party code (see below), and import any module (e.g., from
@tt{ciaobld(_)}, the builder libraries).

@subsection{Items}

A bundle is organized as a tree of @em{items}, which can be built,
installed, or cleaned separately (as the target @tt{B.I} of builder
commands). An item is declared with @tt{'$builder_hook'(item_nested(I))},
and its contents with hooks @tt{I:T}, where @tt{T} is one of the
targets of the manifest or one of these:

@begin{itemize}
@item @tt{cmd_raw(Kind, File, Props)}: a command that is not compiled
  from Prolog (e.g., a shell script);
@item @tt{eng(Main, Opts)}: an engine (C code), from its main module;
@item @tt{assets(Dir)}: data files of the bundle;
@item @tt{item_dep(I2)}: another item that must be built first.
@end{itemize}

E.g., @tt{ciaowasm} defines an engine for WebAssembly as an item:

@begin{verbatim}
'$builder_hook'(item_nested(engwasm32)).
'$builder_hook'(engwasm32:eng('src/ciaoengwasm', [
  usepath(at_bundle(core, 'engine')),
  cross('EMSCRIPTEN', wasm32)
])).
@end{verbatim}

@subsection{Build steps}

Each builder command runs some @em{steps} on the bundle and its items:
@tt{prepare_build_bin} and @tt{build_bin} (for @tt{build}, grade
@tt{bin}), @tt{prepare_build_docs} and @tt{build_docs} (grade
@tt{docs}), @tt{clean_bin}, @tt{register} and @tt{unregister},
@tt{test}, @tt{bench}, and @tt{analyze}. By default a step does what
the targets of the item say (e.g., @tt{build_bin} compiles its
@tt{lib} and @tt{cmd} targets). A hook for a step replaces that
default for the item; @tt{prepare_build_bin} and
@tt{prepare_build_docs} only add work before the build (e.g., checking
or generating files). E.g., the @tt{core} bundle generates its
@apl{ciao-env} command with:

@begin{verbatim}
'$builder_hook'(ciao_env:build_bin) :-
    copy_as_cmd(core, shscript, ~bundle_path(core, 'cmds'), 'ciao-env').
@end{verbatim}

A bundle can also define its own commands, run with @tt{ciao
custom_run B Name Args}, with hooks @tt{custom_run(Name, Args)}.

@subsection{Configuration flags}

A configuration flag of the bundle (see @tt{ciao configure}) is
declared with @tt{:- bundle_flag(Name, Opts)}. @tt{Name} must match
@tt{[a-z][0-9a-z_]*}. The options are:

@begin{itemize}
@item @tt{comment(Text)}, @tt{details(Text)}: a short and a long
  description;
@item @tt{valid_values(Vs)}: the allowed values;
@item @tt{rule_default(V)}, or @tt{rule_default(V, Goal)}: the default
  value, which the user can change; @tt{Goal} computes it, and may
  read other flags with @tt{flag(F(V2))} (of this bundle) or
  @tt{flag(B:F(V2))};
@item @tt{rule_set_value(V, Goal)}: a value computed by @tt{Goal},
  which the user does not choose;
@item @tt{needed_if(Cond)}: the flag only applies when @tt{Cond} holds
  (e.g., @tt{flag(register_shell(yes))});
@item @tt{interactive}, or @tt{interactive([advanced])}: asked by
  @tt{configure --interactive} (in the advanced mode only);
@item @tt{default_value_comment(V, Text)}: why the default is @tt{V};
@item @tt{config_prolog_flag(Flag, Vs, V)}: the builder sets the
  Prolog flag @tt{Flag} to the value of this flag (when it is not
  @tt{V}) in the compilations it runs.
@end{itemize}

The value of a flag is read with @tt{get_bundle_flag(B:Name)} (from
@lib{bundle/bundle_flags}). E.g., from the @tt{core} bundle:

@begin{verbatim}
:- bundle_flag(register_shell, [
    comment(\"Register in the shell startup files\"),
    valid_values(['yes', 'no']),
    rule_default('yes'),
    interactive
]).
@end{verbatim}

@subsection{Foreign dependencies and third-party code}

External tools needed by a bundle are declared with facts
@tt{m_bundle_foreign_dep(B, Kind, Name, Description)}: a command
(@tt{Kind = cmd}) that must be available, or an @apl{npm} package
(@tt{Kind = npm}) that is installed in the @tt{third-party/}
directory of the root, both by @pred{third_party_custom_install/1}
(from @lib{ciaobld(third_party_custom)}), usually called from a
hook. A bundle that binds a third-party library declares:

@begin{itemize}
@item @tt{:- third_party_flags(Props)}: the configuration flags
  @tt{preinstalled} (use the library installed in the system),
  @tt{enabled}, and @tt{auto_install} (download and build it), as
  allowed by @tt{Props} (@tt{allow_auto_install}, @tt{allow_dummy}
  for bindings that work without the library);
@item @tt{:- def_third_party(Name, Props)}: how to download and build
  the library (@tt{version/1}, @tt{source_url/1},
  @tt{source_md5/1}, @tt{build_system/1}, ...), used by
  @pred{auto_install/2} (from @lib{ciaobld(third_party_install)});
@item @tt{m_bundle_foreign_config_tool(B, Lib, Tool)}: the
  configuration tool of the library (e.g., @tt{gsl-config}), for its
  compiler and linker options.
@end{itemize}

E.g., from the @tt{ciao_gsl} bundle:

@begin{verbatim}
:- third_party_flags([
    name(\"GSL (third party)\"),
    bindings_name(\"GSL bindings\"),
    allow_auto_install,
    allow_dummy
]).
@end{verbatim}

@section{Layout of the build directory}

@begin{note}
This section describes the current layout of the @tt{build/}
directory of a workspace, for reference. It is internal to the build
system and it may change between versions: only the commands and
options of the builder are a stable interface (and the @tt{build/bin}
and @tt{build/doc} directories, where commands and manuals are). It
can be skipped.
@end{note}

@begin{description}
@item{@tt{build/bin}} the commands of the bundles
@item{@tt{build/libexec}} auxiliary commands
@item{@tt{build/cache}} compiled modules (@tt{.po}, @tt{.itf}, ...),
  named after their bundle and their path in it
  (@tt{<bundle>.<path>}), so that the name does not depend on where
  the bundle is
@item{@tt{build/eng/<eng>/objs/<OS><ARCH>}} the engines, one
  directory per platform
@item{@tt{build/bundlereg}} the registry of each bundle
  (@tt{B.bundlereg}: its alias paths, relative to the bundle), its
  configuration (@tt{B.bundlecfg}) and the configuration flags given
  by the user (@tt{B.bundlecfg_input})
@item{@tt{build/doc}} the manuals
@item{@tt{build-boot}} the bootstrap build (only at the root)
@end{description}
").

% TODO: Missing licensing and authorship metadata.

