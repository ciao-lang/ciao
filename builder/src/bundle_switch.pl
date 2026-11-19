:- module(bundle_switch, [], [assertions, fsyntax, ciaobld(bundledef_calls)]).

:- doc(title, "Disabled bundles").

:- doc(module, "A bundle is disabled when its registry entry is
   @tt{B.bundlereg-off} instead of @tt{B.bundlereg}: nothing of it is
   loaded at start-up (no alias paths); the builder lists, configures
   and cleans it, and skips it for every other command (see
   @pred{internals:reload_bundleregs_off/0}).  The options @tt{--disable
   B} and @tt{--enable B} of @tt{ciao configure} rename the entry,
   before the bundles are configured; configure also asks whether the
   bundles it tries can be enabled (their foreign dependencies can be
   obtained, and their hook @tt{can_enable/1}).  A @tt{distclean} of a
   bundle forgets its @tt{--disable}, as the flags given to configure
   (see @pred{forget_disable/1}).").

:- use_module(library(lists), [member/2, reverse/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(terms), [atom_concat/2]).
:- use_module(library(system), [rename_file/2]).
:- use_module(engine(internals),
    ['$bundle_id'/1, '$bundle_id_off'/1, '$bundle_regfile'/2,
     reload_wksps/0, reload_bundleregs_off/0]).
:- use_module(library(bundle/bundle_info), [bundle_dep/3]).
:- use_module(library(bundle/bundle_flags), [restore_missing_bundle_flags/0]).
:- use_module(ciaobld(messages_aux), [normal_message/2]).
:- use_module(ciaobld(manifest_compiler), [ensure_load_manifest/1]).
:- use_module(library(objtraits/objtraits_rt), [obj_defines/3]).

% ---------------------------------------------------------------------------
% configure --disable B and --enable B

:- export(apply_switches/3).
% Apply the options --disable B (the Bs in Off) and --enable B (the Bs
% in On) of configure, before it configures the bundles in Configured:
% an error if an enabled bundle (not in Off) requires one in Off, or
% one in On requires a disabled bundle (not in On); the enabled bundles
% with one of them as an optional dependency, not in Configured, are to
% be reconfigured
apply_switches(Off, On, Configured) :-
    ( member(B, Off), check_disable(B, Off), fail ; true ),
    ( member(B, On), check_enable(B, On), fail ; true ),
    Switched = ~findall(B, ( member(B, Off), '$bundle_id'(B)
                           ; member(B, On), '$bundle_id_off'(B) )),
    ( % (failure-driven loop)
      member(B, Off), '$bundle_id'(B),
        rename_reg(B, off),
        normal_message("~w: disabled", [B]),
        fail
    ; true
    ),
    ( % (failure-driven loop)
      member(B, On), '$bundle_id_off'(B),
        rename_reg(B, on),
        normal_message("~w: enabled", [B]),
        fail
    ; true
    ),
    reconfigure_note(~sort(~findall(O, ( member(B, Switched),
                                         optional_on(O, B),
                                         \+ member(O, Configured) )))).

% B (to disable) is required by no enabled bundle outside Off
check_disable(B, Off) :-
    Rs = ~findall(R, ( requires(R, B), \+ member(R, Off) )),
    ( Rs = [] -> true
    ; throw(error_msg("cannot disable `~w': required by ~w as a non-optional dependency~n(to disable them too: ciao configure ~w)",
                      [B, ~names(Rs), ~opts(disable, ~sort(~append(Off, ~closure(required_by, B))))]))
    ).

% B (to enable) requires no disabled bundle outside On
check_enable(B, On) :-
    Ds = ~findall(D, ( requires_off(B, D), \+ member(D, On) )),
    ( Ds = [] -> true
    ; throw(error_msg("cannot enable `~w': it requires ~w, disabled~n(to enable them too: ciao configure ~w)",
                      [B, ~names(Ds), ~opts(enable, ~sort(~append(On, ~closure(disabled_req, B))))]))
    ).

% Bs: Bundle and the bundles reached from it by Rel (required_by: the
% enabled bundles that require it; disabled_req: the disabled bundles
% it requires), transitively, each after those reached from it (an
% order in which to disable or enable them)
closure(Rel, Bundle) := ~reverse(~closure_(Rel, Bundle, [])).

closure_(Rel, B, Seen0) := Seen :-
    ( member(B, Seen0) -> Seen = Seen0
    ; Next = ~findall(N, rel(Rel, B, N)),
      Seen = [B|~closure_list(Rel, Next, Seen0)]
    ).

closure_list(_, [], Seen) := Seen.
closure_list(Rel, [N|Ns], Seen0) := ~closure_list(Rel, Ns, ~closure_(Rel, N, Seen0)).

rel(required_by, B, R) :- requires(R, B).
rel(disabled_req, B, D) :- requires_off(B, D).

% R (enabled) requires B (not an optional dependency)
requires(R, B) :-
    '$bundle_id'(R), bundle_dep(R, B, Props), \+ member(optional, Props).

% O (enabled) has B as an optional dependency
optional_on(O, B) :-
    '$bundle_id'(O), bundle_dep(O, B, Props), member(optional, Props).

% B requires D, which is disabled
requires_off(B, D) :-
    bundle_dep(B, D, Props), \+ member(optional, Props), '$bundle_id_off'(D).

:- export(forget_disable/1).
% Enable B again if it was disabled (configure --disable, or by
% can_enable/1), as a distclean of B forgets its configuration: unless
% it requires a disabled bundle (as for --enable); the next configure
% asks whether it can be enabled (it is new: no configuration)
forget_disable(B) :-
    ( '$bundle_id_off'(B) ->
        ( Ds = ~findall(D, requires_off(B, D)), Ds = [_|_] ->
            normal_message("~w: stays disabled: it requires ~w, disabled", [B, ~names(Ds)])
        ; rename_reg(B, on),
          normal_message("~w: enabled (its configuration is removed)", [B])
        )
    ; true
    ).

% Rename the bundlereg of Bundle to its State (on or off), and reload
rename_reg(Bundle, State) :-
    '$bundle_regfile'(Bundle, File),
    ( atom_concat(On, '-off', File) -> true ; On = File ),
    atom_concat(On, '-off', Off),
    ( State = off -> rename_file(On, Off) ; rename_file(Off, On) ),
    reload_wksps,
    reload_bundleregs_off,
    restore_missing_bundle_flags.

% Bs (enabled) have an optional dependency that was enabled or disabled
reconfigure_note([]) :- !.
reconfigure_note(Bs) :-
    normal_message("reconfigure the bundles with an optional dependency enabled or disabled: ciao configure ~w",
                   [~spaced(Bs)]).

% `a', `b', ...
names([B]) := ~atom_concat(['`', B, '\'']) :- !.
names([B|Bs]) := ~atom_concat(['`', B, '\', ', ~names(Bs)]).

% a b ...
spaced([B]) := B :- !.
spaced([B|Bs]) := ~atom_concat([B, ' ', ~spaced(Bs)]).

% --Kind B1 ... --Kind Bn
opts(Kind, [B]) := ~atom_concat(['--', Kind, ' ', B]) :- !.
opts(Kind, [B|Bs]) := ~atom_concat(['--', Kind, ' ', B, ' ', ~opts(Kind, Bs)]).
% ---------------------------------------------------------------------------
% Trying to enable bundles (when configured, see builder_cmds.pl)

:- export(try_enable_bundles/2).
% Try to enable each of Bs (configured): an enabled one that cannot be
% enabled (can_enable/1) is disabled, with the enabled bundles that
% require it, and it is an error if it is in Required (given
% --enable); a disabled one is enabled if it can be
try_enable_bundles(Bs, Required) :-
    ( % (failure-driven loop)
      member(B, Bs),
        try_enable(B, Required),
        fail
    ; true
    ).

try_enable(B, Required) :-
    '$bundle_id'(B), !, % enabled: keep it if it can be
    ( can_enable(B, no(Why)) ->
        auto_disable(B, Why),
        ( member(B, Required) ->
            throw(error_msg("cannot enable `~w': ~s", [B, Why]))
        ; true
        )
    ; true
    ).
try_enable(B, _) :- % disabled: enable it if it can be
    ( Ds = ~findall(D, requires_off(B, D)), Ds = [_|_] ->
        normal_message("~w: stays disabled: it requires ~w, disabled", [B, ~names(Ds)])
    ; can_enable(B, no(Why)) ->
        normal_message("~w: stays disabled: ~s", [B, Why])
    ; rename_reg(B, on),
      normal_message("~w: enabled", [B]),
      reconfigure_note(~findall(O, optional_on(O, B)))
    ).

% Disable B (it cannot be enabled: Why) and the enabled bundles that
% require it, transitively, each with its reason
auto_disable(B, Why) :-
    Rs = ~closure(required_by, B), % (dependents first, B last)
    ( % (failure-driven loop)
      member(R, Rs), R \== B,
        Ds = ~findall(D, ( requires(R, D), member(D, Rs) )),
        rename_reg(R, off),
        normal_message("~w: disabled: it requires ~w, which cannot be enabled", [R, ~names(Ds)]),
        fail
    ; true
    ),
    rename_reg(B, off),
    normal_message("~w: disabled: ~s", [B, Why]),
    reconfigure_note(~sort(~findall(O, ( member(X, Rs), optional_on(O, X) )))).

% R: whether B can be enabled: no(Why) if a foreign dependency of B
% cannot be obtained (see foreign_config:foreign_dep_can_enable/2),
% else the answer of its hook can_enable/1 (none: yes)
can_enable(B, R) :-
    ensure_load_manifest(B),
    ( foreign_dep_can_enable(B, R0), R0 = no(_) -> R = R0
    ; obj_defines(B, bundledef_config, can_enable(_)) ->
        (B as bundledef_config).can_enable(R)
    ; R = yes
    ).

:- use_module(ciaobld(foreign_config), [foreign_dep_can_enable/2]).
