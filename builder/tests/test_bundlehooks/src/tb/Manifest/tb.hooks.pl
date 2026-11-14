:- module(_, [], [ciaobld(bundlehooks)]).
:- use_module(engine(io_basic), [display/1, nl/0]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(mytr).
:- use_module(ciaobld(bundle_configure), [bundle_flag_datum/3]).
:- use_module(ciaobld(bundlehooks/item_flags), [item_flag_datum/3, item_dep_props/3]).

% (the bundle and its items also implement mytr)
:- impl(mytr).
hello(world).
item_dep(engine). % (a bare head: of the bundle)

% items, nested (blocks in a block)
engine {
    explicit_only.
    hello(eng).
    item_dep(other).
    sub {}.
}.

% flags
flag(with_x) {
    comment("Use X").
    valid_values(['yes', 'no']).
    rule_default(no).
}.
flag(other) {
    comment("Other").
    valid_values(['a', 'b']).
    rule_default(a).
}.

% a foreign dependency, as a block (and its flag libx.origin, since it
% has a detection and a source)
foreign_dep(libx) {
    pkg_config(libx).
    version('1.0').
    source_url(tar('http://example.invalid/libx-1.0.tar.gz')).
}.

% optional items: opt_a (present), opt_b (needs opt_a), nested
% (nest.opt_n, always present), and a non-optional item that uses opt_b
% when it is on
opt_a {
    optional('opt_a').
    comment("Optional A").
    details("Some optional part.").
    lib('opt_a').
}.
opt_b {
    optional('opt_b').
    comment("Optional B").
    lib('opt_b').
}.
opt_b.item_dep(opt_a).
uses_b {}.
uses_b.item_dep(opt_b, [optional]).
nest {
    opt_n {
        optional.
        comment("Optional N").
    }.
}.

% (what the builder reads, printed by a custom command)
custom_run(show, []) :-
    findall(K, bundle_flag_datum(tb, K, _), Fs), display(flags(Fs)), nl,
    findall(K-V, flag_default(K, V), Ds), display(defaults(Ds)), nl,
    findall(L-V, tp_version(L, V), Ts), display(foreign_dep(Ts)), nl,
    findall(K, (tb as bundledef_item).'$children'(K, _), Is), display(items(Is)), nl,
    findall(K, ('tb.engine' as bundledef_item).'$children'(K, _), Js), display(engine_items(Js)), nl,
    findall(W, (tb as mytr).hello(W), Ws), display(hello(Ws)), nl,
    findall(W, ('tb.engine' as mytr).hello(W), Es), display(engine_hello(Es)), nl,
    findall(D, (tb as bundledef_item).item_dep(D), BDs), display(deps(BDs)), nl,
    findall(D, ('tb.engine' as bundledef_item).item_dep(D), EDs), display(engine_deps(EDs)), nl,
    findall(D, ('tb.other' as bundledef_item).item_dep(D), ODs), display(other_deps(ODs)), nl,
    findall(D, ('tb.other' as bundledef_item).item_alias(D), OAs), display(other_alias(OAs)), nl,
    findall(D-Ps, item_dep_props('tb.uses_b', D, Ps), UDs), display(uses_b_deps(UDs)), nl,
    findall(K-Ns, ( item_flag_datum(tb, K, D), (D as bundle_flag).needs(yes, Ns) ), INs), display(item_needs(INs)), nl,
    findall(K-C, ( item_flag_datum(tb, K, D), (D as bundle_flag).details(C0), atom_codes(C, C0) ), ICs), display(item_details(ICs)), nl.

% (rule: the default needs another flag, see flag/1, only in configure)
flag_default(K, V) :-
    bundle_flag_datum(tb, K, D),
    catch((D as bundle_flag).rule_default(V), _, V = rule).

tp_version(L, V) :-
    (tb as bundledef).foreign_dep(L, D),
    (D as foreign_dep).version(V).
