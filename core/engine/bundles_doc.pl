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
eng(<RelPathEngMain>, [<Opt>, ...]).
manual(<ManName>, [main=<RelPathDocCfg>, ...]).
readme(<OutName>, [main=<RelPathSrc>, ...]).
test_dir(<RelPath>).
@end{verbatim}

where:
@begin{itemize}
@item @tt{version/1} specifies the bundle version.
@item @tt{depends/1} declares dependencies with other bundles.
@item @tt{alias_paths/1} declares @concept{path alias}es.
@item (multiple) @tt{lib/1} declares directories containing compilable modules.
@item (multiple) @tt{cmd/2} declares entry points for commands (executables).
@item (multiple) @tt{eng/2} declares engines (C code, see
  @lib{emugen}), from their main module. The options are
  @tt{usepath(Spec)} (another directory with engine sources, e.g.,
  @tt{at_bundle(core, 'engine')}), @tt{cross(OS, Arch)}
  (cross-compilation, e.g., @tt{cross('EMSCRIPTEN', wasm32)}), and
  @tt{h_alias(Dir)} (the directory of its C headers, @tt{ciao} by
  default).
@item (multiple) @tt{manual/2} declares entry points for manuals.
@item (multiple) @tt{readme/2} declares generated readme files.
@item (multiple) @tt{test_dir/1} declares directories with unit tests
  (recursively), run by @tt{ciao test}.
@end{itemize}

@bf{Items:} the contents of a bundle form a tree of @em{items}, which
can be built, installed, or cleaned separately, as the target
@tt{B.I} of the builder commands (e.g., @tt{ciao build core.engine}).
A sentence @tt{I.S}, where @tt{I} is the path of an item (e.g.,
@tt{tools}, or @tt{tools.extra} for the item @tt{extra} nested in
@tt{tools}), declares @tt{S} for that item, and the item itself if it
is new. Several sentences may have the same path. @tt{S} is one of:

@begin{itemize}
@item @tt{cmd/1}, @tt{cmd/2}, or @tt{eng/2}, as above;
@item @tt{item_dep(I2)}: the item @tt{I2} (a path from the bundle) is
  built first; @tt{item_dep(I2, Props)} with properties, as for
  bundles (@tt{[optional]}: only when @tt{I2} is on, see
  @ref{Optional items});
@item @tt{item_alias(I2)}: the item is another name for @tt{I2};
@item @tt{explicit_only}: the item is not built with its parent, only
  when it is named as a target or it is a dependency.
@end{itemize}

E.g., the engine of @tt{core} is the item @tt{core.engine}:

@begin{verbatim}
engine.eng('engine/ciaoengine', []).
@end{verbatim}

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
  list, @tt{~/.ciao} by default, none if the user has no home
  directory: no @tt{HOME} and no passwd entry); the first one is where
  @tt{ciao get} downloads new bundles.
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

Hooks are the clauses whose head is one of the hooks listed in
@ref{Reference of hooks} (the members of the traits grouped by the
alias @tt{bundledef}, defined in the module @tt{bundledef_traits} of the
builder). A hook @tt{H} applies to the
bundle, and @tt{I.H} to its item at the path @tt{I} (as in the
manifest, e.g., @tt{engine} or @tt{tools.extra}); a hook can have a
body (@tt{H :- Body}), which is run when the builder uses it. Any other
clause defines an ordinary predicate, so the names of hooks cannot be
used for them. By convention, a comment @tt{% (hook)} precedes each
run of clauses of the same hook with a plain head (a dotted head is
always a hook). The hooks
module can also declare configuration flags and third-party code (see
below), and import any module (e.g., from @tt{ciaobld(_)}, the builder
libraries).

A grade defined outside the builder has a trait of its own for its
steps (e.g., the @tt{wasm} grade of the @tt{ciaowasm} bundle, the
trait @tt{bundledef_wasm}: @tt{build_wasm/0} and
@tt{install_wasm/0}), defined in a module (here @tt{grade_wasm}). A
hooks module that defines those steps imports that module
(@tt{:- use_module(ciaobld(grade_wasm))}) and declares
@tt{:- impl(bundledef_wasm)}: the bundle and all its items (also
those declared before) implement it, and its steps are written as
other hooks (@tt{H} or @tt{I.H}).

An item is declared by a block: @tt{I @{ H1. ... Hn. @}} declares the
item @tt{I} and defines its hooks @tt{H1}, ..., @tt{Hn} (the same as
@tt{I @{@}} and @tt{I.H1}, ..., @tt{I.Hn}); a block in a block is
nested (@tt{a @{ b @{ H. @} @}} is the item @tt{a.b} with the hook
@tt{H}). Configuration flags have a block of their own,
@tt{flag(Name) @{ ... @}} (see below), and so do third-party
libraries, @tt{foreign_dep(Lib) @{ ... @}} (both belong to the bundle,
not to an item).

If the hooks module does not compile (e.g., a hook @tt{I.H} for an
item that is not declared, or a clause @tt{I.H} where @tt{H} is not
a hook), the builder stops with an error.

@subsection{Items}

A block @tt{I @{ ... @}} declares the item at the path @tt{I}, whose
parent (the path without its last name) must be the bundle or an item
declared before; a hook @tt{I.T} needs that declaration before it, or the item in the manifest (the manifest is
part of the hooks module: its sentences come before the hooks, and an
item path in it declares its items). Declaring an item more than once
(in the hooks module or in the manifest) has the effect of declaring
it once. The items come in the order of their declarations, those of
the manifest first. @tt{T} is one of the targets of the manifest or
one of these:

@begin{itemize}
@item @tt{cmd_raw(Kind, File, Props)}: a command that is not compiled
  from Prolog (e.g., a shell script);
@item @tt{assets(Dir)}: data files of the bundle.
@end{itemize}

E.g., @tt{ciaowasm} defines its @tt{ciaosh-wasm} command as an item,
whose build copies a script instead of compiling it:

@begin{verbatim}
ciaosh_wasm {
    cmd('ciaosh-wasm', [main='NONE_AUTOGEN', shscript, ...]).
    build_bin :-
        cmd_build_copy(core, shscript, ~ciaosh_wasm_sh, 'ciaosh-wasm').
}.
@end{verbatim}

or, one by one:

@begin{verbatim}
ciaosh_wasm {}.
ciaosh_wasm.cmd('ciaosh-wasm', [main='NONE_AUTOGEN', shscript, ...]).
ciaosh_wasm.build_bin :-
    cmd_build_copy(core, shscript, ~ciaosh_wasm_sh, 'ciaosh-wasm').
@end{verbatim}

@subsection{Optional items}

An item with @tt{optional(P)} is built only when its flag is @tt{yes}:
the flag @tt{B:I} of the bundle @tt{B} for the item at the path
@tt{I} (e.g., @tt{--ciaopp:tr_parallel=no}, or @tt{--b:a.c=no} for a
nested item), with its comment and details. It defaults to @tt{yes}
when the item is present, that is, the path @tt{P} (relative to the
bundle) exists (it may be left out of a distribution), and the
optional items that it needs are on; @tt{optional} (with no path) is
an item that is always present. When it is @tt{yes} the bundle has the
compilation fact @tt{has_B__I} (with @tt{__} for each dot in @tt{I},
e.g., @tt{has_b__a__c}), else it is declared with no clauses, so that
@tt{:- if(has_B__I)} is false and a misspelled name is an error (see
@tt{builder_aux:generate_config_auto/2}, which also declares
@tt{has_B} for each optional dependency @tt{B}, present or not):

@begin{verbatim}
ctchecks {
    optional('src/ctchecks').
    comment(\"Cost support for compile-time checking (ctchecks)\").
    details(\"Interval checks of cost functions and cost function plots in\n\"||
            \"the static checker.\").
    lib('src/ctchecks').
}.
ctchecks.item_dep(infercost). % (needs the optional item infercost)
ctchecks.item_dep(res_plai).
@end{verbatim}

An optional item needs the optional items of its @tt{item_dep/1}; an
item that is not optional can only use them as @tt{item_dep(I2,
[optional])}. An item that is off is not built with its parent, and
naming it as a target is an error. The @tt{lib/1} directories of an
item belong to it: the other @tt{lib/1} directories of the bundle
leave them out, whether the item is on or not (e.g., @tt{lib('src')}
of the bundle does not compile @tt{src/ctchecks}). @tt{ciao info}
shows the value of the flag of each optional item.

An optional item with @tt{needs_dep(D)} also needs the
optional dependency @tt{D} of its bundle (declared in @tt{depends/1}):
its flag defaults to @tt{no}, and cannot be @tt{yes}, when @tt{D} is
not active (absent, disabled, or not accepted by
@tt{optional_dep_active/1}). E.g., the part of @tt{ciaopp} that needs
@tt{poly_clpq}:

@begin{verbatim}
polyhedra_clpq {
    optional('domains/polyhedra_clpq').
    needs_dep(poly_clpq).
    comment(\"Polyhedra domain based on CLP(Q) (polyhedra_clpq)\").
    lib('domains/polyhedra_clpq').
}.
@end{verbatim}

@subsection{Build steps}

Each builder command runs some @em{steps} on the bundle and its items:
@tt{prepare_build_bin} and @tt{build_bin} (for @tt{build}, grade
@tt{bin}), @tt{prepare_build_docs} and @tt{build_docs} (grade
@tt{docs}), @tt{clean_bin}, @tt{register} and @tt{unregister},
@tt{test}, @tt{bench}, and @tt{analyze_} (for @tt{analyze}). By
default a step does what the targets of the item say (e.g.,
@tt{build_bin} compiles its @tt{lib} and @tt{cmd} targets). A hook
for a step replaces that default for the item; @tt{prepare_build_bin} and
@tt{prepare_build_docs} only add work before the build (e.g., checking
or generating files). E.g., the @tt{core} bundle generates its
@apl{ciao-env} command with:

@begin{verbatim}
ciao_env.build_bin :-
    copy_as_cmd(core, shscript, ~bundle_path(core, 'cmds'), 'ciao-env').
@end{verbatim}

A bundle can also define its own commands, run with @tt{ciao
custom_run B Name Args}, with hooks @tt{custom_run(Name, Args)}.

@subsection{Configuration flags}

A configuration flag of the bundle (see @tt{ciao configure}) is
declared with a block @tt{flag(Name) @{ ... @}}, whose clauses are its
properties; @tt{Name} must match @tt{[a-z][0-9a-z_]*}. The properties
are:

@begin{itemize}
@item @tt{comment(Text)}, @tt{details(Text)}: a short and a long
  description;
@item @tt{valid_values(Vs)}: the allowed values;
@item @tt{rule_default(V)}, or a rule @tt{rule_default(V) :- Goal}:
  the default value, which the user can change (@tt{Goal} computes
  it);
@item a rule @tt{rule_set_value(V) :- Goal}: a value computed by
  @tt{Goal}, which the user does not choose;
@item a rule @tt{needed_if :- Cond}: the flag only applies when
  @tt{Cond} holds (e.g., @tt{flag(register_shell(yes))});
@item @tt{interactive}, or @tt{interactive([advanced])}: asked by
  @tt{configure --interactive} (in the advanced mode only);
@item @tt{default_comment(Text)}: shown with the default value;
@item @tt{default_value_comment(V, Text)}: why the default is @tt{V};
@item @tt{needs(V, Needs)}: the value @tt{V} requires each element of
  @tt{Needs}, @tt{B:F=V2} (a value of another flag) or @tt{path(Dir)}
  (a directory of the bundle);
@item @tt{config_prolog_flag(Flag, Vs, V)}: the builder sets the
  Prolog flag @tt{Flag} to the value of this flag (when it is not
  @tt{V}) in the compilations it runs.
@end{itemize}

The rules are clauses of the hooks module: their bodies may call its
predicates (an undefined one stops the builder, as any error in the
module) and use any control construct, run left to right;
@tt{flag(F(V2))} (of this bundle) or @tt{flag(B:F(V2))} reads another
flag, configured first if needed.

The value of a flag is read with @tt{get_bundle_flag(B:Name)} (from
@lib{bundle/bundle_flags}). E.g., from the @tt{core} bundle:

@begin{verbatim}
flag(register_shell) {
    comment(\"Register in the shell startup files\").
    valid_values([yes, no]).
    rule_default(yes).
    interactive.
}.
@end{verbatim}

@subsection{Foreign dependencies and third-party code}

A foreign dependency (code that is not from us) is declared as a
block @tt{foreign_dep(Name) @{ ... @}}: how the system's copy is
detected, and how to download and build it (a library), or a command
of the system, or a set of packages of a package manager.  E.g.:

@begin{verbatim}
foreign_dep(node) {
    cmd(node).
    comment(\"Node.js (https://nodejs.org)\").
}.
foreign_dep(npm_packages) {
    build_system(npm).
    package('esbuild').
    package('split.js').
}.
@end{verbatim}

A clause of a block can also be written after it, outside, as
@tt{D(K).H :- B} (e.g.,
@tt{foreign_dep(npm_packages).package('mathjax@@4').}, under a
conditional compilation directive); this holds for the elements of
any map (blocks @tt{flag(K) @{ ... @}} too).

@tt{cmd(Name)} detects a command in the @tt{PATH} (with no source,
it can only come from the system); with @tt{version(V)}, the oldest
version accepted, its version is the first number in the first line of
@tt{Name --version}.  @tt{comment(Str)} says what it is (in the reason
when it is missing).  @tt{build_system(M)} for a
package manager @tt{M} (@apl{npm}) makes the block its packages
(@tt{package(Name)} clauses, which may be rules), installed by
@tt{M} (which needs its command, e.g., @tt{npm}) into a directory of
@tt{third-party/} shared by all bundles (for @apl{npm},
@tt{third-party/3rd-npm/}); they can only be our own.
Its properties are @tt{config_tool(Tool)} (a configuration
tool, e.g., @tt{gsl-config}: found in the @tt{PATH}, it gives the
location and version of the system's copy, with @tt{--prefix} and
@tt{--version}, and the compiler and linker options of the library) or
@tt{pkg_config(Name)} (the same through @apl{pkg-config}),
@tt{depends(Ls)} (the blocks @tt{Ls} of the bundle that our build of
this library needs, e.g., @tt{depends([gmp])} for PPL),
@tt{indirect} (the bundle uses this library only through the blocks
that depend on it), @tt{version(V)} (the version of our own build,
and the oldest system copy accepted: an older one is not used, nor
one whose version cannot be read, i.e., @tt{Name --version} fails or
prints no number, or @tt{Tool --version} or @tt{pkg-config
--modversion} give nothing or something that is not numbers separated
by dots, optionally followed by @tt{-Pre}),
@tt{source_url(URL)} and
@tt{source_md5(MD5)} (or @tt{source_url(Platform, URL)} and
@tt{source_md5(Platform, MD5)}, for a platform), @tt{patch(File)},
@tt{build_system(S)} (@tt{gnu_build_system}, @tt{prebuilt} or
@tt{custom}), @tt{option1(Opt)} and @tt{option2(Opt, V)} (the options
@tt{--Opt} and @tt{--Opt=V} of its @tt{configure}),
@tt{update_config_scripts}, @tt{libdir(Dir)} (for @tt{prebuilt}), and,
for @tt{custom}, the rules @tt{custom_configure(Env)},
@tt{custom_build(Env)} and @tt{custom_install(Env)}.

A block with both a detection and a source (or packages) gives the
bundle the configuration flag @tt{Name.origin} (e.g.,
@tt{--ciao_ppl:gmp.origin=only_system}), how the library is obtained:
@tt{system_then_own} (the default: the system's copy if found, else
our own build, when the block has a source for the platform),
@tt{only_system} or @tt{only_own}; its default is the flag
@tt{builder:foreign_origin} (e.g.,
@tt{--builder:foreign_origin=only_own} for every foreign dependency
with that flag).  The other blocks have a fixed choice: only the
system's copy (no source, e.g., a command), or only our own (no
detection, e.g., packages).  The bundle can be enabled only if the
choice of each of its blocks can be satisfied here (else configure
disables it, with the reason).

A block with @tt{config_tool(Tool)} or @tt{cmd(Tool)} also gives the
bundle the configuration flag @tt{Name.path}, the system's tool: by
default @tt{Tool} found in the @tt{PATH} (empty if it is not found),
else the path or name given at configure (e.g.,
@tt{--ciao_emacs:emacs.path=/usr/local/bin/emacs-29}).  A block has
at most one of @tt{config_tool/1}, @tt{pkg_config/1} and
@tt{cmd/1}.

A bundle has one copy of each library.  A system copy of a library was
built with the system's copies of its dependencies, so it is used only
if each dependency allows them (its flag is not @tt{only_own}, and it
is detected in the system when something else uses it); our own build
of a library is built with the chosen copy of each dependency (the
detected location of a system copy is passed to its build, in
@tt{CPPFLAGS}, @tt{LDFLAGS} and @tt{PKG_CONFIG_PATH}), after our own
builds of its dependencies.  An @tt{indirect} library comes with the
system copies of the libraries that use it (no detection), is chosen by
its flag when our own build of one of them needs it, and is not needed
otherwise.

Our own copies are inside the tree and relocatable, while a system
copy is referred to by its location in this machine: a tree that is
copied to other machines (a binary distribution, or an executable,
e.g., made by @tt{ciaoc -S}, with its shared libraries in @tt{lib/}
next to it) needs every foreign
dependency built here, with @tt{--builder:foreign_origin=only_own}.

The hooks ask for the choice with @pred{foreign_dep_use_own/1} (from
@lib{ciaobld(foreign_config)}): @tt{foreign_dep_use_own(B:L)}, the
library @tt{L} of @tt{B} is our own build (with @tt{L} unbound, some
library of @tt{B} is).  A block with no detection has no usable system
copy.  The tool of @tt{config_tool(Tool)} may be a path (e.g., a
script of the bundle).

Before @tt{prepare_build_bin} of a bundle, the builder installs (if
needed) and activates its libraries whose choice is our own build,
each after its dependencies: the source is downloaded into
@tt{third-party/cache/} (kept, so that a reinstall does not need the
network), built, and installed into @tt{third-party/store/}, whose
entries are shared by the bundles with a block of the same name and
version.  An entry records the bundle that installed it and the
properties of its block that affect the build: a block with other
properties is an error, which names the bundle to uninstall it from (or
the blocks must agree).

The command @tt{ciao foreign:install B} does the same on request (or
@tt{B.L}, only for the library @tt{L}, whatever its choice);
@tt{foreign:uninstall B.L} removes its installed copy and its
downloaded source; @tt{foreign:activate} and @tt{foreign:deactivate}
link the installed copy into @tt{third-party/}, or remove those links;
and @tt{foreign:info B} (or @tt{B.L}) shows how they are
obtained: per library, whether it is indirect and its dependencies,
its flag @tt{L.origin} and the choice, the system's copy found
(location and version), and our own build
(version, a source for the platform, installed, for which bundle,
active) (see @tt{ciao
help-all}, \"Foreign third-party code\").

A body calls a hook @tt{H} of a bundle @tt{B} explicitly, with
@tt{(B as bundledef).H}, as in @lib{traits} (the hook as defined in
the hooks module or in the manifest of @tt{B}; a call to an unknown
hook is reported).

E.g., from the @tt{ciao_gsl} bundle:

@begin{verbatim}
foreign_dep(gsl) {
    config_tool('gsl-config').
    version('2.6').
    source_url(tar('http://ftp.gnu.org/gnu/gsl/gsl-2.6.tar.gz')).
    source_md5(\"bda73a3dd5ff2f30b5956764399db6e7\").
    build_system(gnu_build_system).
}.
@end{verbatim}

@subsection{Reference of hooks}

The hooks are the members of the traits grouped by the alias
@tt{bundledef}, one per part of the builder that reads them. The
manifest has only facts of the data members (version, dependencies,
targets, and the structure of items); the other hooks, and rules,
are written in the hooks module. The description of the bundle (the trait @tt{bundledef_desc}:
@tt{version/1}, @tt{alias_paths/1}, @tt{dep/2} from @tt{depends/1},
@tt{service/2}) is usually in the manifest.

The targets of the bundle and its items (@tt{T} and @tt{I.T} in the
manifest and in the hooks; the traits @tt{bundledef_bin},
@tt{bundledef_docs} and @tt{bundledef_tasks}):

@begin{description}
@item{@tt{lib(Dir)}} (grade @tt{bin}) modules compiled by @tt{build}
@item{@tt{lib_force_build(Dir)}} (@tt{bin}) force the build of
  @tt{Dir} (with @tt{lib/1})
@item{@tt{skip_lib(Dir)}} (@tt{bin}) a subdirectory that @tt{lib/1}
  does not compile (e.g., a part switched off by its flag; a rule, as
  @tt{lib/1})
@item{@tt{src(Dir)}} (@tt{bin}) sources that are not compiled
@item{@tt{assets(Dir)}, @tt{assets(Dir, Files)}} (@tt{bin}) other files
@item{@tt{cmd(Main)}, @tt{cmd(Name, Props)}} (@tt{bin}) a command
@item{@tt{cmd_raw(Kind, File, Props)}} (@tt{bin}) a command not
  compiled from Prolog
@item{@tt{eng(Main, Opts)}} (@tt{bin}) an engine (see @tt{eng/2} in
  the manifest)
@item{@tt{manual(Name, Props)}} (@tt{docs}) a manual
@item{@tt{readme(Out, Props)}} (@tt{docs}) a generated readme file
@item{@tt{test_dir(Dir)}} (@tt{test}) the unit tests of the modules
  under @tt{Dir}, run by @tt{test} (a @tt{test} hook replaces them)
@end{description}

The properties of @tt{cmd(Name, Props)} are @tt{main=F} (its main
module), @tt{kind=K} (@tt{plexe} by default, or @tt{shscript} for a
script), @tt{libexec} (an auxiliary command, not in @tt{build/bin}),
@tt{static} (a static executable), @tt{standalone}, and
@tt{bootstrap_ciaoc} (compiled with the bootstrap compiler); those of
@tt{cmd_raw/3} include @tt{link_as(Name)} (another name for the
command).

The structure of a bundle (the trait @tt{bundledef_item}):

@begin{description}
@item{@tt{I @{ ... @}}} (in the hooks)
  @tt{I} is an item; implicit for the items of the manifest
@item{@tt{item_alias(I)}} the item is another name for @tt{I}
@item{@tt{item_dep(I)}} @tt{I} is built first
@item{@tt{explicit_only}} the item is not built with its parent
@end{description}

The steps (a hook with the name of a step replaces its default for the
item; in the traits @tt{bundledef_bin}, @tt{bundledef_docs},
@tt{bundledef_analyze} and @tt{bundledef_tasks}):

@begin{description}
@item{@tt{build}} @tt{prepare_build_bin}, @tt{build_bin},
  @tt{prepare_build_docs}, @tt{build_docs}
@item{@tt{clean}} @tt{clean_bin}, @tt{clean_docs}
@item{@tt{install}, @tt{uninstall}} @tt{install_bin},
  @tt{install_docs}, @tt{uninstall_bin}, @tt{uninstall_docs}
@item{@tt{register}, @tt{unregister}, @tt{test}, @tt{bench}} the step
  of the same name
@item{@tt{analyze}} @tt{analyze_}
@item{@tt{custom_run}} @tt{custom_run(Name, Args)}
@end{description}

Configuration (the trait @tt{bundledef_config}):
@tt{cond_config_fact(Flag, Value, Fact)} (@tt{Fact} is
one of the configuration facts generated for compiling the code that
uses the bundle, when its flag @tt{Flag} has value @tt{Value}),
@tt{optional_dep_active(Dep)} (an optional dependency, declared with
@tt{optional} in @tt{depends/1}, that is present and enabled, is used
only if this hook accepts it, when the bundle defines it), and
@tt{can_enable(R)} (@tt{R} is @tt{yes} or @tt{no(Why)}: whether the
bundle can be enabled here, asked after its flags are configured, when
configure tries to enable it (the bundle is named, given a flag on the
command line or @tt{--enable}, or not configured yet); with
@tt{no(Why)} it is disabled, with the bundles that require it, and it
is an error if it was given @tt{--enable}; see the options
@tt{--disable} and @tt{--enable} of @tt{ciao configure}).
Declarations:
@tt{flag(Name) @{ ... @}}, @tt{foreign_dep(Name) @{ ... @}}.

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
@item{@tt{build/tmpcomp}} the bootstrap build: the stages of the boot
  (@tt{stage1} for the bootstrap compiler) and @tt{stageF} (only at the root)
@end{description}
").

% TODO: Missing licensing and authorship metadata.

