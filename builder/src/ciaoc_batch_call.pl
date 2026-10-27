:- module(ciaoc_batch_call, [], [datafacts]).

% Auxiliary file to call ciaoc in batch mode from invoke_ciaosh_batch/1
% (many modules compiled from the same process).
%
% IMPORTANT: Keep it as simple as possible!

% TODO: This (with some changes) may be part of ciaoc

:- use_module(library(format), [format/3]).
:- use_module(library(lists), [length/2, select/3]).
:- use_module(library(system), [mktemp_in_tmp/2]).
:- use_module(library(system_extra), [del_file_nofail/1]).
:- use_module(library(llists), [flatten/2]).
:- use_module(engine(stream_basic)).
:- use_module(library(stream_utils), [string_to_file/2]).
:- use_module(library(pathnames), [path_get_relative/3]).

:- use_module(library(compiler), [make_po_batch/2]).
:- use_module(library(compiler/c_itf), [cleanup_itf_cache/0]).
:- use_module(library(assertions/assrt_lib),
    [get_code_and_related_assertions/5,
     cleanup_code_and_related_assertions/0]).
:- use_module(engine(internals),
    [po_filename/2,
     itf_filename/2,
     asr_filename/2,
     ast_filename/2]).
:- use_module(library(compiler/up_to_date)).

:- export(compile_mods/5).
% Process modules, sequentially: first the .po files, all in one
% compiler session (they update the .itf files, which the other actions
% depend on), then the other actions for each module
compile_mods(Modules, CompActions0, BaseDir, RelDir, ReportMode) :-
    length(Modules, N),
    ( select(do_gpo, CompActions0, CompActions) ->
        gpo_all(Modules, BaseDir, RelDir, ReportMode, N),
        Show = no % (already shown)
    ; CompActions = CompActions0,
      Show = yes
    ),
    ( CompActions = [] -> true
    ; compile_mods_(Modules, CompActions, Show, BaseDir, RelDir, ReportMode, 1, N)
    ),
    display_done(ReportMode).

compile_mods_([], _CompActions, _Show, _BaseDir, _RelDir, _ReportMode, _I, _N).
compile_mods_([M|Ms], CompActions, Show, BaseDir, RelDir, ReportMode, I, N) :-
    compile_mod(M, CompActions, Show, BaseDir, RelDir, ReportMode, I, N),
    I1 is I + 1,
    compile_mods_(Ms, CompActions, Show, BaseDir, RelDir, ReportMode, I1, N).

compile_mod(m(_, _, FileName), CompActions, Show, BaseDir, RelDir, ReportMode, I, N) :-
    show_progress(Show, BaseDir, RelDir, ReportMode, I, N, FileName),
    do_comp_actions(CompActions, FileName),
    cleanup_itf_cache. % TODO: needed?

do_comp_actions([], _FileName).
do_comp_actions([Action|Actions], FileName) :-
    do_comp_action(Action, FileName),
    do_comp_actions(Actions, FileName).

do_comp_action(do_gaf, FileName) :- gaf(FileName).

% (after the .po files: as assrt_lib needs_processing/3, the .asr is
% generated again when older than the .itf, which is written whenever
% the module is compiled, e.g., when an included file changed)
gaf(FileName0) :-
    % (absolute path needed in *_filename/2)
    absolute_file_name(FileName0, FileName),
    get_base_name(FileName, FileBase),
    asr_filename(FileBase, FileNameAsr),
    itf_filename(FileBase, FileNameItf),
    ( up_to_date(FileNameAsr, FileName),
      up_to_date(FileNameAsr, FileNameItf) ->
        true
    ; gen_asr_file_main_rel(FileName)
    ).

gen_asr_file_main_rel(FileName0) :-
    absolute_file_name(FileName0, FileName),
    gen_dummy_file(FileName, DummyBase, DummyPl),
    gen_asr_file(DummyPl),
    itf_filename(DummyBase, DummyItf),
    del_file_nofail(DummyPl),
    del_file_nofail(DummyItf),
    del_file_nofail(DummyBase). % (created by mktemp_in_tmp/2)

gen_asr_file(FileName) :-
    get_code_and_related_assertions(FileName, _M, _Base, _Suffix, _Dir),
    cleanup_itf_cache,
    cleanup_code_and_related_assertions.

gen_dummy_file(FileName, DummyBase, DummyPl) :-
    % (DummyBase must be an absolute path)
    mktemp_in_tmp('tmpciaoXXXXXX', DummyBase),
    atom_concat(DummyBase, '.pl', DummyPl),
    atom_codes(FileName, SFileName),
    flatten([
            ":- module(_, _, [assertions]).\n" ||
            ":- use_module(\'" || SFileName,
            "\').\n" ||
            "main."], Content),
    string_to_file(Content, DummyPl).

% The .po files of Modules: make_po/1 of each (which decides what to
% compile from the .itf dependencies, included files too), in one
% compiler session (make_po_batch/2)
gpo_all(Modules, BaseDir, RelDir, ReportMode, N) :-
    module_files(Modules, Files),
    set_fact(gpo_count(0)),
    make_po_batch(Files, gpo_progress(BaseDir, RelDir, ReportMode, N)),
    cleanup_itf_cache.

:- data gpo_count/1.

gpo_progress(BaseDir, RelDir, ReportMode, N, FileName) :-
    retract_fact(gpo_count(I0)),
    I is I0 + 1,
    assertz_fact(gpo_count(I)),
    show_progress(yes, BaseDir, RelDir, ReportMode, I, N, FileName).

show_progress(no, _BaseDir, _RelDir, _ReportMode, _I, _N, _FileName).
show_progress(yes, BaseDir, RelDir, ReportMode, I, N, FileName) :-
    ( path_get_relative(BaseDir, FileName, File0) -> File = File0
    ; File = FileName
    ),
    display_progress(ReportMode, RelDir, File, I, N).

% (absolute, so that they do not depend on the working directory)
module_files([], []).
module_files([m(_, _, FileName0)|Ms], [FileName|Fs]) :-
    absolute_file_name(FileName0, FileName),
    module_files(Ms, Fs).

% TODO: (partially) duplicated
get_base_name(FileName, FileBase) :-
    atom_concat(FileBase, '.pl',  FileName).

% ---------------------------------------------------------------------------
% Cleaning

% Clean compilation files for individual modules (Base is file without .pl suffix)
:- export(clean_mods/1).
clean_mods([]).
clean_mods([Base|Bases]) :- clean_mod(Base), clean_mods(Bases).

% TODO: complete, replace sh version
%      "$1.asr"
%      "$1.ast"
%      "$1.docdecl"
%      "$1.itf"
%      "$1.po"
%      "$1.testout"
%      "$1""_""$CIAOOS$CIAOARCH"".o"
%      "$1""_""$CIAOOS$CIAOARCH"".a"
%      "$1""_""$CIAOOS$CIAOARCH"".so"
%      "$1""_""$CIAOOS$CIAOARCH"".dll"
%      "$1""_""$CIAOOS$CIAOARCH"".dylib"
%      "$1""_""$CIAOOS$CIAOARCH""_glue.c"
%      "$1""_""$CIAOOS$CIAOARCH""_glue.o"
%      "$1""_""$CIAOOS$CIAOARCH""_inline.c"
clean_mod(Base) :-
    itf_filename(Base, Itf),
    po_filename(Base, Po),
    del_file_nofail(Itf),
    del_file_nofail(Po).

% ---------------------------------------------------------------------------
% Messages for compilation progress

% TODO: it must have same format as normal_message, share code?

display_progress(repmode(Count,EraseLine), RelDir, File, I, N) :-
    ( I = 1 -> C = '' ; newline_code(EraseLine, C) ),
    ( Count = yes ->
        format(user_error, "~w   compiling [~w/~w] ~w/~w ", [C, I, N, RelDir, File])
    ; format(user_error, "~w   compiling ~w/~w ", [C, RelDir, File])
    ).

display_done(repmode(_,EraseLine)) :-
    newline_code(EraseLine, C),
    format(user_error, "~w", [C]).

% newline_code(EraseLine, Code)
%newline_code(yes, '\r').
newline_code(yes, '\33\[2K\r'). % erase line and carriage-return 
newline_code(no,  '\n').

