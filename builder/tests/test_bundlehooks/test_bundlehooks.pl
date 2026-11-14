:- module(test_bundlehooks,
    [members/0, info/0, err_path_member/0, err_flag_prop/0, err_block/0,
     err_call/0, err_old_forms/0, err_foreign_deps/0, err_items/0,
     err_foreign_dep_clause/0, err_optional_items/0],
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
:- use_module(library(lists), [append/3, member/2]).
:- use_module(library(format), [format/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(config_common), [cmd_path/4]).

:- test members + not_fails
   # "Bare members, path heads on items, nested items (blocks in a
      block), flags and a foreign dependency (blocks; the latter also
      gives a flag), :- impl(T) for a trait defined in an imported
      module (the bundle and its items implement it), and item names
      (paths from the bundle) in item_dep/1 and item_alias/1 of the
      bundle, of items in hooks and in Manifest.pl, and optional items
      (their flags, after the others: defaults, needs and details; the
      flag of a nested one is its path) and item_dep/2".
members :-
    ciao_ws(tb, [custom_run, tb, show], St, Out),
    status_ok(St, Out),
    same(Out, "flags([with_x,other,libx.origin,opt_a,opt_b,nest.opt_n])\n"||
              "defaults([-(with_x,no),-(other,a),-(libx.origin,rule),-(opt_a,yes),-(opt_b,rule),-(nest.opt_n,yes)])\n"||
              "foreign_dep([-(libx,1.0)])\n"||
              "items([other,engine,opt_a,opt_b,uses_b,nest])\n"||
              "engine_items([sub])\n"||
              "hello([world])\n"||
              "engine_hello([eng])\n"||
              "deps([tb.engine])\n"||
              "engine_deps([tb.other])\n"||
              "other_deps([tb.engine.sub])\n"||
              "other_alias([tb.engine])\n"||
              "uses_b_deps([-(tb.opt_b,[optional])])\n"||
              "item_needs([-(opt_a,[path(opt_a)]),-(opt_b,[path(opt_b),=(:(tb,opt_a),yes)]),-(nest.opt_n,[])])\n"||
              "item_details([-(opt_a,Some optional part.\n"||
              "Defaults to \"yes\" when its sources are present.),-(opt_b,Defaults to \"yes\" when its sources are present.),-(nest.opt_n,Defaults to \"yes\" when its sources are present.)])\n").

:- test info + not_fails
   # "The items of the bundle (not theirs) in ciao info, with the value
      of the flag of an optional one (unset: not configured)".
info :-
    ciao_ws(tb, [info, tb], St, Out),
    status_ok(St, Out),
    has(Out, "  - tb.engine (explicit only)\n"),
    has(Out, "  - tb.opt_a (optional: unset)\n").

:- test err_path_member + not_fails
   # "A path head for a member that no trait of the item has".
err_path_member :-
    bad_ws(tberr1, ["(lns 3-3) Unknown member nope/1 of trait bundledef"]).

:- test err_flag_prop + not_fails
   # "A bundle flag with an unknown property".
err_flag_prop :-
    bad_ws(tberr2, ["Unknown member nope/1 of trait bundle_flag"]).

:- test err_block + not_fails
   # "A block for a member that is not a map".
err_block :-
    bad_ws(tberr3, ["Unknown map member foo of bundledef"]).

:- test err_call + not_fails
   # "A call to a member that its trait does not have".
err_call :-
    bad_ws(tberr4, ["(lns 2-2) Unknown member nope/1 of trait bundledef in a call"]).

:- test err_items + not_fails
   # "A flag in the block of an item, and a foreign dependency in the
      block of a nested item (checked when the builder loads the
      bundle)".
err_items :-
    bad_ws(tberr7, ["Invalid flag(x) in the item tberr7.a (flags and foreign dependencies belong to the bundle) at 'tberr7'",
                    "Invalid foreign_dep(y) in the item tberr7.a.b (flags and foreign dependencies belong to the bundle) at 'tberr7'"]).

:- test err_old_forms + not_fails
   # "The list forms of flags and third-party libraries: unknown
      declarations, which stop the build".
err_old_forms :-
    bad_ws(tberr5, ["(lns 2-4) unknown declaration bundle_flag(f,",
                    "(lns 5-7) unknown declaration def_third_party(libx,"]).

:- test err_foreign_deps + not_fails
   # "Foreign dependencies and flags, checked when the builder loads the
      bundle (all reported): depends/1 on a name that is not a block, a
      cycle, an indirect block that no block depends on, packages
      without a package manager, or the converse, two detections, a
      depends/1 that is not a list of names, and an invalid flag name".
err_foreign_deps :-
    bad_ws(tberr6, ["foreign_dep(a) depends on 'nope', which is not a block foreign_dep(nope) at 'tberr6'",
                    "foreign_dep(b) depends on itself (a cycle of depends/1) at 'tberr6'",
                    "foreign_dep(c) depends on itself (a cycle of depends/1) at 'tberr6'",
                    "foreign_dep(d) is indirect but no block depends on it at 'tberr6'",
                    "foreign_dep(e) has package/1 clauses but no build_system(M) of a package manager",
                    "foreign_dep(f) has build_system(npm) but no package/1 clauses at 'tberr6'",
                    "foreign_dep(h) has more than one detection ([pkg_config,cmd]) at 'tberr6'",
                    "foreign_dep(i) has an invalid depends(x)",
                    "Invalid bundle flag name 'Bad' (it must match [a-z][0-9a-z_]*) at 'tberr6'"]).

:- test err_foreign_dep_clause + not_fails
   # "A clause foreign_dep(K).H with no block before (a compilation
      error)".
err_foreign_dep_clause :-
    bad_ws(tberr8, ["Clause for foreign_dep(g) with no element foreign_dep(g) declared before"]).

:- test err_optional_items + not_fails
   # "Optional items, checked when the builder loads the bundle: a name
      that is also a flag, no comment/1, optional and optional(P), __ in the name, a
      non-optional item that needs an optional one, a cycle of
      item_dep/1,2, and an invalid name".
err_optional_items :-
    bad_ws(tberr9, ["Duplicated bundle flag name 'dup' at 'tberr9'",
                    "The item tberr9.nocomment is optional but has no comment/1 at 'tberr9'",
                    "The item tberr9.twice has more than one optional/0,1 at 'tberr9'",
                    "The item tberr9.bad__name is optional and its name has __ (a dot in its compilation fact) at 'tberr9'",
                    "The item tberr9.plain needs the optional item tberr9.dup (an optional dependency is item_dep(dup, [optional])) at 'tberr9'",
                    "The item tberr9.c1 depends on itself (a cycle of item_dep/1,2) at 'tberr9'",
                    "The item tberr9.c2 depends on itself (a cycle of item_dep/1,2) at 'tberr9'",
                    "The item tberr9.Opt is optional but its name is not a valid flag name"]).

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

% Building the bundle Case fails, with each of Msgs in its output, twice
% (the errors are reported again)
bad_ws(Case, Msgs) :-
    mktempdir_in_tmp('test_bundlehooks_XXXXXX', WS),
    bundle_path(builder, ~path_concat('tests/test_bundlehooks/src', Case), Src),
    process_call(path(cp), ['-R', Src, WS], [status(_)]),
    ciao(WS, ['rescan-bundles', WS], _, _),
    ( bad_build(WS, Case, Msgs), bad_build(WS, Case, Msgs) -> OK = yes ; OK = no ),
    rmtempdir(WS),
    OK = yes.

bad_build(WS, Case, Msgs) :-
    ciao(WS, [build, Case], St, Out),
    ( St \== 0 -> true
    ; format(user_error, "expected the build to fail, got:~n~s~n", [Out]), fail
    ),
    \+ ( member(Msg, Msgs), \+ has(Out, Msg) ).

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
