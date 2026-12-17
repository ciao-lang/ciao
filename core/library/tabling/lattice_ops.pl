:- module(lattice_ops,
    [lat_subsumptive/1, lat_fold_op/1, lat_closure_name/3,
     lat_join/5, lat_fold_all/6, lat_fold_init/2, lat_fold_step/4,
     lat_positions/2, lat_index_key/3, lat_replace_arg/4],
    [assertions, hiord]).

:- doc(title, "Aggregation over lattices and folds").

% (not `lattice': tablingcc/examples/lattice.pl has that module name)

:- doc(author, "Jose F. Morales").

:- doc(module, "The answer-aggregation algebra behind tabling's answer
   subsumption (mode-directed tabling), separated from the answer store it
   happens to run over -- both @lib{tabling} and @lib{tablingcc} read a moded
   declaration with it.

   Two kinds of aggregation, which behave differently and must not be
   confused:

   @begin{description}
   @item{@bf{Subsumptive} (@tt{min}, @tt{max}, @tt{lattice(Join)},
     @tt{po(Leq)})} a LATTICE JOIN applied AT STORAGE TIME. One folded
     value is kept per index and a new contribution either moves it (and
     the change must be propagated, so dependents re-fire and the
     computation relaxes to a fixpoint) or does not.
   @item{@bf{Fold} (@tt{sum}, @tt{count})} NOT lattice operations: they
     have no idempotent join, so folding them at storage time would
     double-count on re-derivation. The raw contributions are stored
     un-subsumed and folded at READ time, once the collection is final.
   @end{description}

   @pred{lat_subsumptive/1} and @pred{lat_fold_op/1} are the classifier;
   getting an operation into the wrong class is the classic answer-
   subsumption bug.

   @section{Bridging a user lattice}

   @tt{lattice(Join)} and @tt{po(Leq)} are parameterised by user code. This
   module takes it as a CLOSURE (@pred{lat_join/5}'s @var{Join}, called as
   @tt{Join(Old, New, Res)}) rather than reaching for a multifile
   predicate, so it does not depend on the client that happens to use it.
   A declaration names the predicate by its name or by its indicator
   (@tt{lattice(or/3)}, @tt{po(leq/2)}): @pred{lat_closure_name/3} reads
   both, for either backend.

   @section{Indexes}

   An @em{index} is the answer's non-aggregated argument positions: two
   answers share an index iff their keys (@pred{lat_index_key/3}, the answer
   with the aggregated positions blanked) are variants, so a map keyed up to
   variants, such as a trie, finds an answer's index in one lookup.  Each
   index keeps one folded value per aggregated position. Several positions
   may be aggregated at once, folded INDEPENDENTLY (componentwise), so the
   kept tuple need not be one that was ever derived --- e.g. max profit AND
   min cost per group.").

:- use_module(library(lists), [member/2]).

% ---------------------------------------------------------------------------
% Classification

:- pred lat_subsumptive(Op) # "@var{Op} folds at STORAGE time (a lattice
   join): @tt{min}, @tt{max}, @tt{lattice}, @tt{po}.".
lat_subsumptive(min).
lat_subsumptive(max).
lat_subsumptive(lattice).
lat_subsumptive(po).

:- pred lat_fold_op(Op) # "@var{Op} folds at READ time over the distinct
   stored contributions: @tt{sum}, @tt{count}. Not lattice operations ---
   they are not idempotent, so storage-time folding would double-count.".
lat_fold_op(sum).
lat_fold_op(count).

:- pred lat_closure_name(Spec, Arity, Name) # "@var{Spec}, the argument of
   @tt{lattice(Spec)} (@var{Arity} 3) or @tt{po(Spec)} (@var{Arity} 2), names
   the predicate @var{Name}/@var{Arity}: written either as the name alone or
   as the predicate indicator @tt{Name/Arity}.  Fails for anything else,
   including an indicator of another arity.".
lat_closure_name(Spec, _, Name) :- atom(Spec), !, Name = Spec.
lat_closure_name(Spec, Arity, Name) :-
    nonvar(Spec), Spec = N/A, atom(N), A == Arity,
    Name = N.

% ---------------------------------------------------------------------------
% The join

:- meta_predicate lat_join(?, pred(3), ?, ?, ?).
:- pred lat_join(Op, Join, Old, New, Res) # "@var{Res} is the join of
   @var{Old} and @var{New} under @var{Op}. @tt{min}/@tt{max} are numeric
   and built in; @tt{lattice} defers to the closure @var{Join}, called as
   @tt{Join(Old, New, Res)}.".
lat_join(min, _, A, B, C) :- ( A < B -> C = A ; C = B ).
lat_join(max, _, A, B, C) :- ( A > B -> C = A ; C = B ).
lat_join(lattice, Join, A, B, C) :- call(Join, A, B, C).

:- meta_predicate lat_fold_all(?, pred(4), ?, ?, ?, ?).
:- pred lat_fold_all(Specs, Join, New, Acc0, Acc, Changed) # "Fold each
   aggregated position of @var{New} into @var{Acc0}, componentwise.
   @var{Specs} is a list of @tt{Pos-Op}. A @tt{lattice} position is joined
   by @var{Join}, called as @tt{Join(Pos, Old, New, Res)}: each position may
   have its own. @var{Changed} is @tt{yes} if any position moved --- the
   signal that dependents must re-fire.".
lat_fold_all([], _, _, Acc, Acc, no).
lat_fold_all([Pos-Op|Specs], Join, New, Acc0, Acc, Changed) :-
    arg(Pos, Acc0, OldV), arg(Pos, New, NewV),
    ( Op == lattice -> call(Join, Pos, OldV, NewV, ResV)
    ; lat_join(Op, _, OldV, NewV, ResV) ),
    ( ResV == OldV -> Acc1 = Acc0, Here = no
    ; lat_replace_arg(Acc0, Pos, ResV, Acc1), Here = yes ),
    lat_fold_all(Specs, Join, New, Acc1, Acc, Rest),
    ( Here == yes -> Changed = yes ; Changed = Rest ).

% ---------------------------------------------------------------------------
% Read-time folds, one contribution at a time

:- pred lat_fold_init(Op, Acc) # "@var{Acc} is the fold of no contribution
   under @var{Op} (@tt{sum} or @tt{count}).".
lat_fold_init(sum, 0).
lat_fold_init(count, 0).

:- pred lat_fold_step(Op, Acc0, Value, Acc) # "@var{Acc} is @var{Acc0} with
   the contribution @var{Value} folded in under @var{Op} (@tt{sum} or
   @tt{count}).".
lat_fold_step(sum, A0, V, A) :- A is A0 + V.
lat_fold_step(count, A0, _, A) :- A is A0 + 1.

% ---------------------------------------------------------------------------
% Indexes and argument surgery

:- pred lat_positions(Specs, Positions) # "The aggregated positions of a
   @tt{Pos-Op} spec list.".
lat_positions([], []).
lat_positions([Pos-_|Rest], [Pos|Ps]) :- lat_positions(Rest, Ps).

:- pred lat_index_key(Positions, Answer, Key) # "@var{Key} is @var{Answer}
   with each argument in @var{Positions} blanked to a fixed placeholder: two
   answers share an index iff their keys are variants.".
lat_index_key(Positions, Ans, Key) :-
    functor(Ans, F, N),
    functor(Key, F, N),
    index_key_args(1, N, Positions, Ans, Key).

index_key_args(I, N, _, _, _) :- I > N, !.
index_key_args(I, N, Positions, Ans, Key) :-
    arg(I, Key, K),
    ( member(I, Positions) -> K = '$agg_hole' ; arg(I, Ans, K) ),
    I1 is I + 1,
    index_key_args(I1, N, Positions, Ans, Key).

:- pred lat_replace_arg(Term, Pos, Val, New) # "@var{New} is @var{Term}
   with argument @var{Pos} replaced by @var{Val}.".
lat_replace_arg(Term, Pos, Val, New) :-
    Term =.. [F|Args],
    replace_nth(Pos, Args, Val, NewArgs),
    New =.. [F|NewArgs].

replace_nth(1, [_|Xs], V, [V|Xs]) :- !.
replace_nth(N, [X|Xs], V, [X|Ys]) :- N > 1, N1 is N - 1, replace_nth(N1, Xs, V, Ys).
