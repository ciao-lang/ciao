:- module(test_bundlehooks,
    [members/0, info/0, err_path_member/0, err_flag_prop/0, err_block/0,
     err_call/0],
    [assertions, fsyntax]).

:- doc(title, "Bundle hooks").

:- doc(module, "Checks the bundle hooks package: each case in @tt{src/}
   is a bundle, copied to a temporary workspace (@tt{CIAOPATH}),
   registered there, and read back by the builder (@tt{ciao info}, a
   @tt{custom_run} hook that prints what the builder reads) or built to
   see its errors, by @tt{ciao} as a separate process.").

:- use_module(library(process), [process_call/3]).
:- use_module(library(system_extra), [mktempdir_in_tmp/2, rmtempdir/1]).
:- use_module(library(pathnames), [path_concat/3]).
:- use_module(library(lists), [append/3]).
:- use_module(library(format), [format/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(config_common), [cmd_path/4]).

:- test members + not_fails
   # "Bare members, path heads on items, nested items, flags (a block
      and a declaration), a third-party library (a block), and :-
      impl(T) for a trait defined in an imported module (the bundle and
      its items implement it)".
members :-
    ciao_ws(tb, [custom_run, tb, show], St, Out),
    status_ok(St, Out),
    same(Out, "flags([with_x,other])\n"||
              "defaults([-(with_x,no),-(other,a)])\n"||
              "third_party([-(libx,1.0)])\n"||
              "items([engine])\n"||
              "engine_items([sub])\n"||
              "hello([world])\n"||
              "engine_hello([eng])\n").

:- test info + not_fails
   # "The parts of the bundle (its items, not theirs) in ciao info".
info :-
    ciao_ws(tb, [info, tb], St, Out),
    status_ok(St, Out),
    has(Out, "  - tb.engine (explicit only)\n").

:- test err_path_member + not_fails
   # "A path head for a member that no trait of the item has".
err_path_member :-
    bad_ws(tberr1, "(lns 3-3) Unknown member nope/1 of trait bundledef").

:- test err_flag_prop + not_fails
   # "A bundle flag with an unknown property".
err_flag_prop :-
    bad_ws(tberr2, "Unknown member nope/1 of trait bundle_flag").

:- test err_block + not_fails
   # "A block for a member that is not a map".
err_block :-
    bad_ws(tberr3, "Unknown map member foo of bundledef").

:- test err_call + not_fails
   # "A call to a member that its trait does not have".
err_call :-
    bad_ws(tberr4, "(lns 2-2) Unknown member nope/1 of trait bundledef in a call").

% ---------------------------------------------------------------------------

% Run ciao Args with the bundle Case in a new workspace (registered
% there first): status St, output Out
ciao_ws(Case, Args, St, Out) :-
    mktempdir_in_tmp('test_bundlehooks_XXXXXX', WS),
    bundle_path(builder, ~path_concat('tests/test_bundlehooks/src', Case), Src),
    process_call(path(cp), ['-R', Src, WS], [status(_)]),
    ciao(WS, ['rescan-bundles', WS], _, _),
    ciao(WS, Args, St, Out),
    rmtempdir(WS).

ciao(WS, Args, St, Out) :-
    cmd_path(core, shscript, 'ciao', Ciao),
    process_call(Ciao, Args,
        [cwd(WS), env(['CIAOPATH'=WS]),
         stdout(string(O)), stderr(string(E)), status(St)]),
    append(O, E, Out).

% Building the bundle Case fails, with Msg in its output, twice (the
% error is reported again)
bad_ws(Case, Msg) :-
    mktempdir_in_tmp('test_bundlehooks_XXXXXX', WS),
    bundle_path(builder, ~path_concat('tests/test_bundlehooks/src', Case), Src),
    process_call(path(cp), ['-R', Src, WS], [status(_)]),
    ciao(WS, ['rescan-bundles', WS], _, _),
    ( bad_build(WS, Case, Msg), bad_build(WS, Case, Msg) -> OK = yes ; OK = no ),
    rmtempdir(WS),
    OK = yes.

bad_build(WS, Case, Msg) :-
    ciao(WS, [build, Case], St, Out),
    ( St \== 0 -> true
    ; format(user_error, "expected the build to fail, got:~n~s~n", [Out]), fail
    ),
    has(Out, Msg).

status_ok(St, Out) :-
    ( St == 0 -> true
    ; format(user_error, "expected status 0, got ~w:~n~s~n", [St, Out]), fail
    ).

has(Out, Str) :-
    ( append(_, Tail, Out), append(Str, _, Tail) -> true
    ; format(user_error, "expected \"~s\" in:~n~s~n", [Str, Out]), fail
    ).

same(Out, Str) :-
    ( Out == Str -> true
    ; format(user_error, "expected:~n~s~ngot:~n~s~n", [Str, Out]), fail
    ).
