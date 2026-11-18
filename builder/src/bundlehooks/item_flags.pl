:- module(item_flags, [bundle_item/2, item_dep_props/3, item_optional/1,
    item_on/1, item_flag_datum/3, item_fact/3], [assertions, ciaobld(bundledef_calls)]).

:- doc(title, "Optional items").

:- doc(module, "An item of a bundle with @tt{optional(P)} or
   @tt{optional} (in its block) is built only when its flag is
   @tt{yes}: the flag @tt{B:P} of the
   item at path @tt{P} of the bundle @tt{B} (e.g., @tt{ciaopp:tr_parallel},
   @tt{tb:a.b}), a flag of the bundle (see
   @tt{bundle_configure:bundle_flag_datum/3}) whose datum is
   @tt{item_flag(B, I)}, implemented here for @tt{bundle_flag}:

   @begin{itemize}
   @item its values are @tt{yes} and @tt{no}, and its default is
     @tt{yes} when the item is present (the path @tt{P} of
     @tt{optional(P)}, relative to the bundle, exists: it may be left
     out of a distribution; an item with @tt{optional} is always
     present), the optional items that it needs are on, and the
     optional dependencies of its @tt{needs_dep(D)} are active (see
     @tt{bundle_group:active_optional_dep/2});
   @item its comment and details are those of the item;
   @item the value @tt{yes} needs that path, the flags of those
     items, and those dependencies.
   @end{itemize}

   An item needs the items of its @tt{item_dep(J)} and @tt{item_dep(J,
   Props)} unless @tt{Props} has @tt{optional}: such a dependency is
   only used when @tt{J} is on (a non-optional item cannot need an
   optional one, see @tt{bundle_check}).  When the flag is @tt{yes},
   the compilation fact @tt{has_B__P} (with @tt{__} for each dot of
   @tt{P}) is in the configuration facts of the bundle (see
   @tt{builder_aux:generate_config_auto/2}).").

:- use_module(library(lists), [member/2, append/3]).
:- use_module(library(aggregates), [findall/3]).
:- use_module(library(system), [file_exists/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(bundle/bundle_flags), [get_bundle_flag/2]).
:- use_module(ciaobld(bundlehooks/bundlehooks_rt), [flag/1]).
:- use_module(ciaobld(manifest_compiler), [split_target/3]).
:- use_module(ciaobld(bundle_group), [active_optional_dep/2]).

:- pred bundle_item(B, I) # "@var{I}: an item of the bundle @var{B}, at
   any depth (in declaration order, parents first, without
   repetitions: an item may be declared in @tt{Manifest.pl} and in the
   hooks).".

bundle_item(B, I) :-
    findall(I0, bundle_item_(B, I0), Is0),
    remove_repeated(Is0, Is),
    member(I, Is).

bundle_item_(B, I) :-
    (B as bundledef_item).'$children'(_, I0),
    ( I = I0 ; bundle_item_(I0, I) ).

remove_repeated([], []).
remove_repeated([X|Xs], [X|Ys]) :-
    remove_all(Xs, X, Xs1),
    remove_repeated(Xs1, Ys).

remove_all([], _, []).
remove_all([Y|Ys], X, Zs) :-
    ( Y == X -> Zs = Zs1 ; Zs = [Y|Zs1] ),
    remove_all(Ys, X, Zs1).

:- pred item_dep_props(I, J, Props) # "@var{I} depends on the item
   @var{J}, with properties @var{Props} (@tt{item_dep(J)} has none).".

item_dep_props(I, J, []) :- (I as bundledef_item).item_dep(J).
item_dep_props(I, J, Props) :- (I as bundledef_item).item_dep(J, Props).

:- pred item_optional(I) # "The item @var{I} is optional.".

item_optional(I) :- (I as bundledef_item).optional, !.
item_optional(I) :- (I as bundledef_item).optional(_), !.

:- pred item_on(I) # "The item @var{I} is built: it is not optional,
   or its flag is @tt{yes}.".

item_on(I) :-
    ( item_optional(I) ->
        split_target(I, B, P),
        get_bundle_flag(B:P, yes)
    ; true
    ).

:- pred item_flag_datum(Bundle, Name, Datum) # "@var{Datum}: the flag
   @var{Name} of @var{Bundle} of one of its optional items (in
   declaration order).".

item_flag_datum(B, Name, item_flag(B, I)) :-
    bundle_item(B, I),
    item_optional(I),
    split_target(I, _, Name).

:- pred item_fact(Bundle, Fact, V) # "@var{Fact}: the compilation fact
   @tt{has_B__P} of an optional item of @var{Bundle}; @var{V} is
   @tt{yes} if the item is on, else @tt{no}.".

item_fact(B, Fact, V) :-
    item_flag_datum(B, P, _),
    ( get_bundle_flag(B:P, yes) -> V = yes ; V = no ),
    atom_codes(B, BCs),
    atom_codes(P, PCs),
    dots_as_underscores(PCs, PCs1),
    append("has_"||BCs, "__"||PCs1, Cs),
    atom_codes(Fact, Cs).

dots_as_underscores([], []).
dots_as_underscores([0'.|Cs], "__"||Ds) :- !, dots_as_underscores(Cs, Ds).
dots_as_underscores([C|Cs], [C|Ds]) :- dots_as_underscores(Cs, Ds).

% J: an optional item that I needs (item_dep without optional)
needed_optional(I, J) :-
    item_dep_props(I, J, Props),
    \+ member(optional, Props),
    item_optional(J).

% P: the path whose existence tells that I is present (relative to its
% bundle; none for optional/0)
item_presence(I, P) :-
    (I as bundledef_item).optional(P).

% ---------------------------------------------------------------------------
% The flags, as objects

:- impl(bundle_flag, item_flag/2).

(item_flag(_, I) as bundle_flag).comment(C) :-
    (I as bundledef_item).comment(C).
(item_flag(_, I) as bundle_flag).details(D) :-
    Sources = "Defaults to \"yes\" when its sources are present.",
    ( (I as bundledef_item).details(D0) ->
        append(D0, "\n"||Sources, D)
    ; D = Sources
    ).
(item_flag(_, _) as bundle_flag).valid_values([yes, no]).
(item_flag(B, I) as bundle_flag).rule_default(V) :-
    ( \+ ( item_presence(I, P), bundle_path(B, P, Path), \+ file_exists(Path) ),
      \+ ( needed_optional(I, J), \+ item_flag_on(J) ),
      \+ ( (I as bundledef_item).needs_dep(D), \+ active_optional_dep(B, D) ) ->
        V = yes
    ; V = no
    ).
(item_flag(_, I) as bundle_flag).needs(yes, Needs) :-
    findall(N, item_need(I, N), Needs).
(item_flag(_, _) as bundle_flag).interactive([advanced]).

% (in a rule: configured first if needed)
item_flag_on(J) :-
    split_target(J, B, P),
    F =.. [P, yes],
    flag(B:F).

item_need(I, path(P)) :- item_presence(I, P).
item_need(I, (B:P)=yes) :- needed_optional(I, J), split_target(J, B, P).
item_need(I, active(D)) :- (I as bundledef_item).needs_dep(D).
