# Network-based installation options

The network installer is delivered as an HTTPs redirection to
`https://raw.githubusercontent.com/ciao-lang/ciao/master/ciao-boot.sh`
(which contains the latest version of the `ciao-boot.sh` script). The
bootstrap script recognizes that it is being called without sources
automatically. Ciao can be installed from the network using a `curl`
pipe from `https://ciao-lang.org/boot` to `sh` in a terminal. This is
probably the fastest/easiest way to install Ciao in binary or source
form.

Examples:

```
# Interactive
curl https://ciao-lang.org/boot -sSfL | sh
# Minimal local installation with prebuilt binaries
curl https://ciao-lang.org/boot -sSfL | sh -s -- --prebuilt-bin local-install
# Full environment
curl https://ciao-lang.org/boot -sSfL | sh -s -- get devenv
# Show network installer help
curl https://ciao-lang.org/boot -sSfL | sh -s -- --help
```

# Manual installation from source

You can get the source code for the latest stable and development
versions of Ciao by cloning the [Ciao repository](https://github.com/ciao-lang/ciao):
```
git clone https://github.com/ciao-lang/ciao
```

Installation of Ciao from source is driven by the `ciao-boot.sh`
script (`ciao-boot.bat` in Windows), which bootstraps and invokes the
Ciao build system.

1. Type `./ciao-boot.sh configure`. This command will attempt to
   detect the configuration options for your system automatically and
   select reasonable defaults.

   Options can be configured interactively using `./ciao-boot.sh
   configure --interactive` or passed explicitly as arguments from the
   command-line (see @ref{Customize your installation} and
   `./ciao-boot.sh help` for more information). In particular, make
   sure the location of the @apl{emacs} executable is set correctly.

2. Type `./ciao-boot.sh fetch devenv` (for the full development
   environment, optional). This will fetch the source of other
   components required for the development environment. This step is
   not needed when compiling Ciao from the *monorepository*.

3. Type `./ciao-boot.sh build`. This will build executables, compile
   libraries, and generate the documentation.

4. Type `./ciao-boot.sh install`. This makes the system available
   from where it was built (see @ref{Using Ciao from where it is
   built}), or, with `--prefix=DIR`, copies it to `DIR` first (see
   @ref{Installing to a prefix}).

Alternatively, `ciao-boot.sh` provides shorthands to perform
configure, build, and install in a single command:

1. Type `./ciao-boot.sh local-install`. The system is used from
   where it is built, for your user.

2. Type `./ciao-boot.sh global-install`. The system is installed to
   `/usr/local` (or `--prefix=DIR`), e.g., as administrator or `root`
   user.

3. Type `./ciao-boot.sh get devenv` to fetch, configure, and install
   the full environment ([devenv](https://github.com/ciao-lang/devenv)
   bundle).

A built Ciao tree does not depend on its location: it can be moved
or copied anywhere and keeps working, with no rebuild. The same holds
for an installation.

# Using Ciao from where it is built
@cindex{installation, local}

`./ciao-boot.sh install` (without `--prefix`) makes the system
available from where it was built: nothing is copied, and the system
is **registered** for your user, i.e., your shell and @apl{emacs}
startup files are updated so that the executables, the manuals and
the Ciao @apl{emacs} mode are found.

Registration adds to @file{~/.bashrc} and @file{~/.zshrc} (for
@apl{sh}-like shells):
```
if [ -x <DIR>/ciao-env ] ; then
  eval "$(<DIR>/ciao-env --sh)"
fi
```
to @file{~/.cshrc} or @file{~/.tcshrc} (for @apl{csh}-like shells):
```
if ( -x <DIR>/ciao-env ) then
  eval `<DIR>/ciao-env --csh`
endif
```
and to your @apl{emacs} init file (e.g., @file{~/.emacs.d/init.el}):
```
(setq ciao-registered-command "<DIR>/ciao")
(if (file-exists-p "<SITEFILE>")
  (load-file (file-truename "<SITEFILE>")))
```
where `<DIR>` is the `build/bin` directory of the tree and
`<SITEFILE>` is `elisp/ciao-site-file.el` in the source of the
`ciao_emacs` bundle. Each block is marked, and registering again
(e.g., another tree, or the same tree after moving it) replaces it.
Depending on your shell, *you may have to log out and back in* for the
changes to take effect.

Registration is controlled by these configuration flags:

 - `--auto-register=no`: `install` does not register (the `install`
   options `--register` and `--no-register` override it for one
   command).
 - `--core:register-shell=no`: do not update the shell startup files.
 - `--core:dotbashrc=FILE`, `--core:dotzshrc=FILE`,
   `--core:dotcshrc=FILE`: the shell startup files to update.
 - `--ciao_emacs:register-emacs=no`: do not update the @apl{emacs}
   init file.
 - `--ciao_emacs:dotemacs=FILE`: the @apl{emacs} init file to update.

`./ciao-boot.sh register` and `./ciao-boot.sh unregister` add and
remove the registration of the system you run.

# Installing to a prefix
@cindex{installation, global}

`./ciao-boot.sh install --prefix=DIR` copies the built system to
`DIR/ciao/<vers>` (like `make install`) and **activates** it: links in
`DIR/bin` to its commands, in `DIR/share/man` and `DIR/share/info` to
its manuals (with entries in the Info `dir` file, when
@apl{install-info} is available), and
`DIR/share/emacs/site-lisp/ciao-site-file.el` to its @apl{emacs} mode.
Nothing is rebuilt. `DIR/bin` must be in the `PATH` of the users
(e.g., `/usr/local/bin`).

An installation to a prefix is not registered by default (e.g., root
installing to `/usr/local` should not change the startup files of
root); add `--register` to register it for your user, which names the
links in `DIR` (e.g., `DIR/bin/ciao-env`), not the installed version.

Several versions can be installed under the same prefix, since each
goes to its own `DIR/ciao/<vers>`. `install` activates the version
being installed (`--no-activate` does not), and the active one can be
changed later with the `activate` command of the installed version:
```
DIR/ciao/<vers>/build/bin/ciao activate
```
(or `ciao activate --prefix=DIR` from a tree of the same version).
`deactivate` removes the links. A registration names the links, so it
is not affected. See @ref{ciao_builder:Installation} for the details.

Once installed, the source tree is no longer needed by the
installation, and it can be cleaned up with `./ciao-boot.sh
distclean`.

# Uninstalling

`./ciao-boot.sh uninstall` (without `--prefix`) unregisters the
system. `./ciao-boot.sh uninstall --prefix=DIR` removes the copy of
this version from `DIR` (and its links, if it is the active one); no
other version is activated in its place. Both accept bundle names, to
uninstall only some bundles.

# Packaging Ciao

Ciao only registers the system for the user who runs it: making it
available to all users of a machine is left to system packaging
(e.g., RPM, Debian, Homebrew, MacPorts).

A package is made from a staged installation:
```
./ciao-boot.sh install --prefix=<STAGE>/usr --no-register
```
which produces exactly the files of an installation to `/usr`, since
an installation has no paths of its location. The package then
provides, e.g., in post-installation scripts:

 - The commands in `/usr/bin` (already in the `PATH`).
 - The Info `dir` entries of the manuals in `/usr/share/info` (e.g.,
   with @apl{install-info}).
 - The @apl{emacs} mode for all users, e.g., a `site-start.d` file
   with:
   ```
   (if (file-exists-p "/usr/share/emacs/site-lisp/ciao-site-file.el")
     (load-file (file-truename "/usr/share/emacs/site-lisp/ciao-site-file.el")))
   ```

# Customize your installation
@cindex{installation, configuration}

You can configure and customize your Ciao installation with the command:
```
./ciao-boot.sh configure
```

Configuration does not depend on where the system will be used or
installed (see above). For 32-bit builds in 64-bit architectures use
the `--core:m32=yes` configuration flag. See `./ciao-boot.sh help` for
other configuration options; an unknown flag is an error.

# Checking for correct installation
@cindex{installation, checking the}

If you have any problems you may want to check @ref{Troubleshooting}.
Otherwise, if everything has gone well, several applications and tools
should be available to a normal user.  Try the following while logged
in as a *normal user* (important in order to check that permissions
are set up correctly):

@include{InstallTest.lpdoc}

Finally, if @apl{emacs} is installed, after starting it (typing
`emacs`) the following should work:

@include{EmacsTesting.lpdoc}

# Environment variables used by Ciao executables

The Ciao executables (including the Ciao development tools themselves)
find the Ciao engine and libraries from their own location, so there
is no need to set any environment variable in order to *run* them.

The environment variable `CIAOROOT` overrides the root of the system
for the executables, and `CIAOPATH` sets the workspaces where bundles
are looked for (by default @file{~/.ciao}, where `ciao get` places
bundles).

# Multiarchitecture installation
@cindex{multiarchitecture installation}

In order to perform a multi-architecture installation, it is possible
to repeat successively the build and installation process for several
architectures from different machines sharing part of their
filesystem.

The Ciao build and installation process maintains separate name spaces
for platform- and architecture-dependant binaries (like the engine
binary, or `.so` or `.dll` gluecode files for the foreign
interface).  Portable Ciao applications (i.e., except self-contained
standalone executables) can run on several machines with different
architectures without any need for recompiling, provided the Ciao
engine and libraries are correctly installed.
