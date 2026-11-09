:- module(nativelink__foreign, [], [assertions, fsyntax]).

:- doc(title, "Native link: the foreign code of an image").
:- doc(author, "The Ciao Development Team").

:- doc(module, "The native link of @apl{ciaoc} (the platform half of
   linking, with the tools of the platform), loaded by @lib{exemaker} as
   a compilation module when an image needs it (it is not part of
   @apl{ciaoc}; it imports only core libraries; it defines the
   hooks @tt{exec_foreign_so_load/3} and
   @tt{exec_foreign_after_link/2}) when it makes an executable for this
   platform that includes modules with foreign
   libraries (in any mode: the program's own and bundle modules by
   default, all of them with @tt{-s} and @tt{-S}).  A standalone
   executable (@tt{-S}) is linked with the C toolchain by default
   (@tt{--po-embed section}): its foreign code is linked in (see
   @lib{nativelink__image}) and nothing is copied.  Otherwise the executable
   @tt{DIR/MAIN} loads them, when it starts, from @tt{DIR/lib/} (the
   flag @tt{foreign_libdir}, relative to the directory of the
   executable, e.g., @tt{../lib} for the commands of
   @tt{build/bin}; see @pred{load_so_rel/2} of
   @lib{engine(internals)}), where they are copied, with the shared
   libraries that they need (transitively, not those of the operating
   system), each relocated to find the others there (see
   @lib{nativelink__shlib}).  So @tt{DIR} can be copied to another machine of
   the same platform.

   Only our own libraries are copied (under the Ciao root or a
   workspace, e.g., the foreign dependencies built in
   @tt{third-party/}): a library of the system (e.g., from Homebrew) is
   an error, which says how to build it here instead
   (@tt{--builder:foreign_origin=only_own}); with
   @tt{ciaoc --allow-system-libs} it is copied too (its licence and
   build target are not ours to check).  The copies are made at every
   link, so they match the bytecode of the modules (a newer library
   with an older module could be wrong).").

:- use_module(library(aggregates), [findall/3]).
:- use_module(library(lists), [member/2]).
:- use_module(library(system), [copy_file/3]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(pathnames), [path_split/3, path_concat/3, path_basename/2]).
:- use_module(engine(internals), [so_filename/2]).
:- use_module(engine(messages_basic), [message/2]).
:- use_module(engine(runtime_control), [current_prolog_flag/2]).
:- use_module(library(compiler/nativelink/nativelink__shlib), [shlib_closure/2, shlib_refs/2, shlib_relocate/2]).

% (hooks of exemaker)

:- multifile exec_foreign_so_load/3.
% Load: how the executable loads the .so of Base (of Module): from the
% directory foreign_libdir (relative to the executable)
exec_foreign_so_load(_Module, _Base, 'basiccontrol:true') :-
    linked_image, !. % (linked in, see nativelink__image)
exec_foreign_so_load(Module, Base, 'internals:load_so_rel'(Module, Rel)) :-
    so_filename(Base, SO),
    path_basename(SO, SOBase),
    current_prolog_flag(foreign_libdir, LibRel),
    path_concat(LibRel, SOBase, Rel).

:- multifile exec_foreign_after_link/2.
% After the link of ExecName, whose modules Bases have .so files: copy
% them, and the libraries they need, into foreign_libdir, relocated
exec_foreign_after_link(ExecName, Bases) :-
    findall(SO, ( member(B, Bases), so_filename(B, SO) ), SOs),
    shlib_closure(SOs, Ls),
    check_libs(Ls),
    findall(F, ( member(F, SOs) ; member(lib(F, K), Ls), K \== base ), Copied),
    check_names(Copied),
    path_split(ExecName, Dir, _),
    current_prolog_flag(foreign_libdir, LibRel),
    LibDir = ~path_concat(Dir, LibRel),
    mkpath(LibDir),
    ( % (failure-driven loop)
      member(F, Copied),
        path_basename(F, Base),
        Copy = ~path_concat(LibDir, Base),
        copy_file(F, Copy, [overwrite]), % (always: the copy is not stale)
        findall(Ref-RBase, ( shlib_refs(F, Refs), member(Ref-RF, Refs),
                             member(RF, Copied), path_basename(RF, RBase) ), Changes),
        shlib_relocate(Copy, Changes),
        fail
    ; true
    ).

% Every library to copy is found, and ours (or standalone_system_libs)
check_libs(Ls) :-
    ( member(lib(_, not_found(Ref)), Ls) ->
        message(error, ['A shared library is not found: ', Ref]),
        fail
    ; true
    ),
    findall(F, member(lib(F, other), Ls), Others),
    ( Others = [] -> true
    ; current_prolog_flag(standalone_system_libs, on) ->
        ( member(F, Others),
            message(warning, ['Copying ', F, ', which is not ours (a copy of the system)']),
            fail
        ; true
        )
    ; message(error, ['These shared libraries are not ours: ', Others,
                      ' (a copy of the system; for an executable that can be copied to other',
                      ' machines build them here: ciao configure --builder:foreign_origin=only_own,',
                      ' or --B:L.origin=only_own for one of them, see ciao foreign:info B;',
                      ' or copy them anyway with ciaoc -S --allow-system-libs)']),
      fail
    ).

% No two libraries to copy have the same name
check_names(Fs) :-
    ( member(F1, Fs), member(F2, Fs), F1 @< F2,
      path_basename(F1, B), path_basename(F2, B) ->
        message(error, ['Two shared libraries with the same name: ', F1, ' and ', F2]),
        fail
    ; true
    ).

% A library, or a standalone executable whose bytecode is in a section
% (its foreign code is linked in, see nativelink__image)
linked_image :-
    ( \+ current_prolog_flag(exec_lib, none) -> true
    ; current_prolog_flag(exec_prefix, engine),
      current_prolog_flag(exec_po_embed, section)
    ).

:- multifile exec_lib_link/5.
% (a library or a linked executable, see nativelink__image)
exec_lib_link(Kind, LibName, BcFile, Bases, WithEngine) :-
    image_link(Kind, LibName, BcFile, Bases, WithEngine).

:- use_module(library(compiler/nativelink/nativelink__image), [image_link/5]).
