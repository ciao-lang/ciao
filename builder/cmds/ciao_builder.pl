:- module(_, [], [fsyntax, assertions, isomodes, regtypes, dcg]).

:- doc(title, "The standalone command-line builder").
:- doc(author, "Jose F. Morales").
:- doc(author, "The Ciao Development Team").

:- doc(module, "
@cindex{builder, standalone} @apl{ciao_builder} is the Ciao standalone
command-line builder. @apl{ciao_builder} can be used to manage Ciao
source code organized as @concept{bundle}s. 

This command is available to the user in two forms: wrapped around the
@tt{ciao-boot.sh} (or @tt{ciao-boot.bat} in Windows) scripts (see
@ref{Bootstrapping the build system}), or as part of the general
@apl{ciao} command-line tool.

@section{Bundles and targets}

The builder works on the bundles of the workspaces (the Ciao root and
those in @tt{CIAOPATH}). See @ref{ciao:Bundles and workspaces} (in the
Ciao reference manual) for the manifest of a bundle, how bundles are
found, and the @tt{build/} directory where the outputs of a workspace
are kept.

Builder commands act on @em{targets}:

@begin{itemize}
@item bundle names: @tt{B}, or @tt{B.item} for one item of it (e.g., a
  single command);
@item directories: a bundle, or a whole workspace;
@item bundle aliases for downloading (e.g.,
  @tt{github.com/jfmc/chat80});
@item none: the bundle (or workspace) of the current directory.
@end{itemize}

Option @tt{-r} extends a command to the dependencies in the same
workspace, and @tt{-x} to those in all workspaces. Commands work by
@em{grades}, @tt{bin} (code) and @tt{docs} (manuals), which can be
selected with @tt{--bin}, @tt{--docs}, or @tt{--grade=G}.

@section{Build phases}

This picture shows a detailed view all the elements of the build and
installation process of a @concept{bundle} or collection of bundles.

@begin{verbatim}
  Phase 0   bootstrapping the build system

  Phase 1   SOURCE ──configure──→ CONFIG

  Phase 2   SOURCE ───build─────→ BUILD
            (needs CONFIG)

  Phase 3   BUILD ──install──→ INSTALLED
            in place:          register
            with --prefix:     copy ──→ activate ──→ (register)
@end{verbatim}

Above, arrows specify actions and nodes are collections of files:

@begin{description}
@item{SOURCE} Source code
@item{CONFIG} Configuration of the source
@item{BUILD} Binaries, compiled libraries, and generated
  documentation (.pdf, .html, etc.)
@item{INSTALLED} The system made available to users: BUILD itself
  (installation in place), or a copy of it under a prefix (see
  @ref{Installation}).
@end{description}

The source distribution only contains SOURCE elements. The actions
@tt{build} and @tt{install} create the BUILD and INSTALLED elements.

@section{Bootstrapping the build system}

@begin{note}
Bootstrapping (@em{phase 0}) is a transparent process and its details
are not needed to understand and use the build system: this section
can be skipped.
@end{note}

The @tt{ciao-boot.sh} (or @tt{ciao-boot.bat} in Windows) command
automatically bootstraps and invokes the Ciao build system. The
process is described below.

Bootstrapping is the process that compiles the Ciao compiler and
builder in an environment where no existing Ciao binary exists. We
follow the same @em{phase 1} and @em{phase 2} steps above but the
whole process is driven by a very simplified version written in
(portable) shell-script code (since there is no running Ciao) and
using the @tt{ciaoc} @em{bootstrap compiler}.

The @tt{ciaoc} bootstrap compiler comes in a pre-compiled bytecode
form. This bytecode, together with the engine parts written in C, can
be executed in most systems with a C compiler. 

Once this bootstrap compiler is available, the system compiles the
bootstrap @apl{ciao_builder}, which drives the rest of the build and
installation process.

This step is transparent to the user and separated in a different
build directory (@tt{build/tmpcomp/}). However, there are options to
force the recompilation and cleaning of that part (see
@tt{ciao-boot.sh} help for more information).

@section{Configuration}

@tt{configure} computes the configuration of each bundle: the values of
its @em{configuration flags}, which select optional parts and give the
paths of external tools and libraries (e.g., the C compiler, or
@apl{emacs}). Each flag has a rule that computes its value, usually by
detecting it in the system; the configuration is stored in the
workspace of the bundle (see @ref{ciao:Layout of the build
directory}). A bundle that is built without being configured gets
these default values, so @tt{configure} is only needed to change
them.

Flags are given on the command line as @tt{--B:flag=value} (bundle
@tt{B}; @tt{builder} flags can omit the bundle name), e.g.,
@tt{ciao configure --core:optim-level=normal}. An unknown flag is an
error. The flags given for a bundle are @em{recorded} and given again
in its next configurations, while the other values are computed again
(e.g., after installing an external tool). Some options of
@tt{configure}:

@begin{itemize}
@item @tt{--interactive}: ask the value of the main flags
@item @tt{--fresh}: do not use the recorded flags
@item @tt{--unset <flag>}: forget the recorded value of a flag
@item @tt{--show-input}: show the recorded flags
@item @tt{--list-flags}, @tt{--describe-flag <flag>},
  @tt{--get-flag <flag>}: show the flags, their meaning, and their
  values
@end{itemize}

@tt{configclean} removes the configuration.

@section{Build}

@tt{build} compiles, for the targets and the selected grades:

@begin{itemize}
@item grade @tt{bin}: the modules of the @tt{lib} directories, the
  commands (@tt{build/bin}), and the engines and foreign code that the
  bundle hooks define;
@item grade @tt{docs}: the manuals (@tt{build/doc}).
@end{itemize}

The build is incremental: only the sources affected by modifications
are recompiled. In some rare cases (changes in the configuration, or
dependencies that the compiler does not track, such as foreign code and
libraries) @tt{clean} is needed before @tt{build}. @tt{ciao info}
shows the dependencies and the items of a bundle.

@section{Installation}

Installing makes a built system available to its users. Since a build
does not depend on its location, there is nothing to rebuild for that:
the system is either used from where it was built, or copied to a
directory of the system (a @em{prefix}, such as @tt{/usr/local}).

@begin{verbatim}
  ┌──────────┐  install                 registration: the shell and
  │          │ ───────────────────────→ emacs startup files of the user
  │  BUILD   │
  │          │  install --prefix=DIR    ┌────────────────────┐
  │          │ ───────────────────────→ │ DIR/ciao/<version> │ a copy of BUILD
  └──────────┘                          └────────────────────┘
       ↑                                          ↑
       │ build                                    │ activate (links)
       │                                          │
  ┌──────────┐                          DIR/bin, DIR/share/man,
  │  SOURCE  │                          DIR/share/info, ...
  └──────────┘
@end{verbatim}

@bf{In place} (@tt{install}): nothing is copied, so no extra space is
needed. The system is @em{registered} for the user:

@begin{itemize}
@item the shell startup files (@tt{~/.bashrc}, @tt{~/.zshrc},
  @tt{~/.cshrc}) get a line that runs @apl{ciao-env}, which puts the
  commands and manuals of the system in @tt{PATH}, @tt{MANPATH} and
  @tt{INFOPATH};
@item the @apl{emacs} init file gets the code that loads the Ciao
  mode.
@end{itemize}

Registering again (another system, or the same one after moving it)
replaces the previous lines. The
@tt{--auto-register}, @tt{--core:register-shell} and
@tt{--ciao_emacs:register-emacs} configuration flags select what
@tt{install} registers, and the options @tt{--register} and
@tt{--no-register} override them for one command.

@bf{To a prefix} (@tt{install --prefix=DIR}): the system is copied to
@tt{DIR/ciao/<version>}, which is a complete Ciao root: its bundles
(sources included, e.g., examples and images) and their outputs. Then
it is @em{activated}, i.e., linked from the standard directories of the
prefix:

@begin{itemize}
@item @tt{DIR/bin}: its commands;
@item @tt{DIR/share/man}, @tt{DIR/share/info}: its manuals (with their
  entries in the Info @tt{dir} file);
@item @tt{DIR/share/emacs/site-lisp}: its @apl{emacs} mode.
@end{itemize}

Since each version is copied to its own
directory, several versions can be installed under the same prefix; the
active one is the one these links point to, and @tt{activate} (run by
the installed version, or with @tt{--prefix=DIR}) makes another one
active. @tt{install --no-activate} installs without changing the active
version, and @tt{deactivate} removes the links. An installation to a
prefix is not registered unless @tt{--register} is given (e.g., root
installing to @tt{/usr/local} should not change its own startup
files); its registration names the links in @tt{DIR}, so activating
another version needs no new registration.

Registration only changes the startup files of the user who runs it.
Making a system available to all the users of a machine (the
@tt{PATH}, the Info @tt{dir} file, a site-wide @apl{emacs} startup
file) is the job of system packages, which are built from a
@em{staged} installation: @tt{install --prefix=<stage>/DIR
--no-register} writes exactly the files of an installation to
@tt{DIR}, since an installation contains no path of its location.

Each step of the installation is undone by its own command:

@begin{table}
@hrow action @& undone by @br
@tt{install} @& @tt{uninstall} @br
@tt{activate} @& @tt{deactivate} @br
@tt{register} @& @tt{unregister}
@end{table}

@tt{uninstall} (with the @tt{--prefix} of @tt{install}) also
deactivates the version if it is active, and unregisters when
@tt{install} registers.

@section{Updating}

Ciao itself and the downloaded bundles are updated with:

@begin{itemize}
@item @tt{ciao-boot.sh update}: updates Ciao, which must be a git
  clone without local changes and on a branch (@tt{git pull
  --ff-only}); then it rebuilds the bootstrap, moves the downloaded
  bundles to their commits (@tt{ciao update --no-build}), installs
  Ciao in place again (@tt{local-install}), which builds everything
  with the new sources, and records that the downloaded bundles are up
  to date (@tt{ciao update --record-only}).
@item @tt{ciao-boot.sh update REF}: the same, but switching first to
  @tt{REF}, a branch (e.g., @tt{master}) or a tag (a snapshot,
  @tt{snapshot/NAME}, or a release, @tt{vX.Y.Z}).
@item @tt{ciao update}: updates only the downloaded bundles, and
  configures, builds, and installs the ones that changed.
@end{itemize}

The commits of the downloaded bundles are given by the lock file
@tt{ciao.lock} at the Ciao root, when it exists (e.g., in a snapshot or
a release, which pins the bundles it was made with); bundles not in it
follow their @tt{master} branch. The same applies to @tt{ciao fetch} and
@tt{ciao get} (options @tt{--lock=File} and @tt{--no-lock}; and
@tt{--origin=URL} fetches from the repositories under another URL,
e.g., a GitLab group, @tt{public} for github or @tt{staging} for the
staging projects, instead of the default origin).

@section{Cleaning}

Configuration and build can be reverted with @em{clean} commands, with
their standard meaning (see the @tt{Makefile} example at
@href{http://www.gnu.org/software/make/manual/html_node/Complex-Makefile.html}):
@tt{clean} removes what was built and keeps the configuration (for a
bundle, its compiled modules, its commands, and its manuals with their
entries in the Info index @tt{build/doc/dir} and their man page links
in @tt{build/doc/manl}; cleaning manuals needs
@apl{lpdoc});
@tt{distclean} also removes the configuration (for a bundle, its
flags, those given to @tt{configure}, and its @tt{--disable}, unless it
requires a disabled bundle).  With no targets,
@tt{distclean} removes everything that configuring and building
created, @tt{build/} (with the bootstrap build area @tt{build/tmpcomp/}),
leaving the sources (with the bootstrap compiler in
@tt{core/bootstrap}).

The following table summarizes the actions that @em{undo} each build
operation (see @ref{Installation} for those of the installation):

@begin{table}
@hrow action @& clean @& distclean @br
boot-build @& @& × (no targets) @br
configure @& @& × @br
build @& × @& ×
@end{table}
").

% TODO: document that opts and flags may end in '--'
% TODO: move cmd_fmt and ciaocl_help together
% TODO: allow --target=Tgt for some commands? (e.g., custom_run)
% TODO: obtain bundle origin from catalog (if possible)

% ===========================================================================

:- use_module(library(errhandle), [default_error_message/1]).
:- use_module(library(messages), [error_message/2]).

:- use_module(ciaobld(builder_cmds), [builder_run/2]).

:- use_module(ciaobld(ciaocl_help)).
:- use_module(ciaobld(ciaocl_parser)).

% ===========================================================================

% Invocation from the command-line interface
:- export(main/1).
main(Args) :-
    catch(main_(Args), E, builder_error(E)),
    !.

% (a module that the builder could not load, e.g., hooks compiled
% against another interface of a module of the builder: status 70, so
% that ciao.skel rebuilds it, see exit_unassembled/0)
builder_error(E) :-
    builder_error_message(E),
    ( E = error(interface_mismatch(_, _, _, _), _) -> exit_unassembled
    ; halt(1)
    ).

:- use_module(engine(internals), [exit_unassembled/0]).
    
main_([Help0|Args]) :-
    norm_underscores(Help0, Help),
    help_mode(Help, Level, Prof), 
    !,
    ( Args = [] ->
        show_help(Level, Prof)
    ; Args = [Arg0] ->
        norm_underscores(Arg0, Cmd),
        show_help_cmd(Cmd, Prof)
    ; fail
    ).
main_(Args) :-
    parse_cmd(Args, Cmd, Opts),
    builder_run(Cmd, Opts),
    post_message(Cmd).

help_mode('help', summary, normal).
help_mode('help_all', all, normal).
help_mode('help_boot', summary, boot).
help_mode('help_all_boot', all, boot).

% ---------------------------------------------------------------------------

:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(library(system_extra), [istty/1]).

% Show a help message after the command (only when run from a TTY)
post_message(Cmd) :-
    ( istty(0) ->
        show_post_message(Cmd)
    ; true
    ).

show_post_message(cmd_on_set(configure(_), _)) :- !,
    normal_message(
"
Please check that all the configuration values above (if any) are
correct. If not, you can change or customize the configuration using
the command line or --interactive configure flag.

To continue the installation, execute 'build' and 'install' commands.", []).
show_post_message(_).

% ===========================================================================
:- doc(section, "Error messages").

builder_error_message(error_msg(Format, Args)) :- !,
    error_message(Format, Args).
builder_error_message(not_in_builder_boot(Cmd)) :- !,
    error_message("Command '~w' only available in 'ciao-boot.sh' or 'ciao-boot.bat'.~n", [Cmd]).
builder_error_message(unknown_target(Target)) :- !,
    error_message(
% ...........................................................................
"'~w' does not look like a valid builder target.~n"||
"~n"||
"It does not correspond to a known bundle name, a path to a bundle, or a path~n"||
"to a workspace containing bundles.~n"||
"~n"||
"Some possible reasons:~n"||
" - target unreachable from CIAOROOT or CIAOPATH~n"||
" - (only for bundles in catalogues) the ACTIVATE mark is missing~n"||
" - Manifest.pl file is invalid~n"||
" - the bundle has not been configured or built~n", [Target]).
builder_error_message(unknown_bundle(Bundle)) :- !,
    error_message("'~w' is not a known bundle.~n", [Bundle]).
builder_error_message(unknown_cmd(Cmd)) :- !,
    error_message("Unknown command '~w'.~n", [Cmd]).
builder_error_message(builder_cmd_failed(Bundle, '', Target)) :- !,
    error_message("Command '~w' on bundle '~w' failed.~n", [Target, Bundle]).
builder_error_message(builder_cmd_failed(Bundle, Item, Target)) :- !,
    error_message("Command '~w' on '~w.~w' failed.~n", [Target, Bundle, Item]).
builder_error_message(E) :-
    default_error_message(E).


