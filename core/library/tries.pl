:- module(tries, [
    trie_new/1,
    is_trie/1,
    trie_destroy/1,
    trie_insert/2,
    trie_insert_new/2,
    trie_insert/3,
    trie_lookup/3,
    trie_contains/2,
    trie_count/2,
    trie_gen/2,
    trie_gen/3,
    trie_keys/2
], [assertions, isomodes]).

:- doc(title, "General term tries (variant-keyed sets and maps)").
:- doc(author, "Jose F. Morales").

:- doc(module, "A reusable term-keyed @em{set} / @em{map}. Keys (and values) are
   kept up to @em{variant} (renaming of variables), with O(term-depth) insert,
   membership and lookup -- a compact alternative to an assert-based O(n) store.

   As a @em{set} use @pred{trie_insert/2}, @pred{trie_insert_new/2} and
   @pred{trie_contains/2}; as a @em{map} use @pred{trie_insert/3} and
   @pred{trie_lookup/3}.

   @section{Handles} A trie is an opaque handle: a wrong-type, unbound or
   destroyed handle is rejected, so misuse fails rather than corrupts. Handles
   are valid only within the current process; free a trie with
   @pred{trie_destroy/1}.

   @begin{alert}
   A thin Prolog wrapper over the native term trie of
   @lib{tabling} (the foreign primitives in @lib{tabling_rt}): the handle is a
   @tt{'$trie'/2} term validated by functor and label (as a stream is). Loading
   this module pulls in the tabling engine -- an accepted coupling, since the
   trie C is built as part of the tabling foreign module.
   @end{alert}
").

:- use_module(library(tabling/tabling_rt),
    ['$trie_new'/1, '$trie_is'/1, '$trie_destroy'/1,
     '$trie_add'/3, '$trie_put'/4, '$trie_lookup'/3, '$trie_contains'/2,
     '$trie_count'/2, '$trie_nth'/4]).
:- use_module(library(between), [between/3]).
:- use_module(library(aggregates), [findall/3]).

:- pred trie_new(-Trie) # "Create a fresh empty trie.".
trie_new(Trie) :- '$trie_new'(Trie).

:- pred is_trie(Trie) # "Succeed iff @var{Trie} is a valid, not-yet-destroyed
   trie handle.".
is_trie(Trie) :- '$trie_is'(Trie).

:- pred trie_destroy(+Trie) # "Invalidate @var{Trie}'s handle and reclaim its
   memory (returned to free lists and reused by later tries); further use of the
   handle fails cleanly (never corrupts). A small residue is reclaimed only by
   @pred{abolish_all_tables/0} (see the bugs below).".
trie_destroy(Trie) :- '$trie_destroy'(Trie).

:- pred trie_insert(+Trie, +Key) # "Set-insert @var{Key} (variant dedup). Always
   succeeds; a duplicate is a no-op and does not overwrite a value @var{Key} may
   carry from @pred{trie_insert/3}.".
trie_insert(Trie, Key) :- '$trie_add'(Trie, Key, _).

:- pred trie_insert_new(+Trie, +Key) # "Set-insert @var{Key} and succeed @em{iff}
   it was not already present. The seen-set primitive: fails, without changing
   @var{Trie}, when @var{Key} is already there.".
trie_insert_new(Trie, Key) :- '$trie_add'(Trie, Key, 1).

:- pred trie_insert(+Trie, +Key, +Value) # "Map @var{Key} to @var{Value},
   overwriting any previous value. Always succeeds.".
trie_insert(Trie, Key, Value) :- '$trie_put'(Trie, Key, Value, _).

:- pred trie_lookup(+Trie, +Key, -Value) # "Reconstruct the @var{Value} mapped
   from @var{Key} (with fresh variables in variable positions); fail if @var{Key}
   is absent. A key added with @pred{trie_insert/2} maps to @tt{true}.".
trie_lookup(Trie, Key, Value) :- '$trie_lookup'(Trie, Key, Value).

:- pred trie_contains(+Trie, +Key) # "Succeed iff @var{Key} is present in
   @var{Trie}.".
trie_contains(Trie, Key) :- '$trie_contains'(Trie, Key).

:- pred trie_count(+Trie, -N) # "@var{N} is the number of distinct keys in
   @var{Trie}.".
trie_count(Trie, N) :- '$trie_count'(Trie, N).

:- pred trie_gen(+Trie, ?Key, ?Value) # "Enumerate, on backtracking, each
   @var{Key} and its @var{Value} in @var{Trie} in insertion order (the snapshot
   is the trie's size at call time).".
trie_gen(Trie, Key, Value) :-
    '$trie_count'(Trie, N),
    N > 0, N1 is N - 1,
    between(0, N1, I),
    '$trie_nth'(Trie, I, Key, Value).

:- pred trie_gen(+Trie, ?Key) # "Enumerate, on backtracking, each @var{Key} in
   @var{Trie} in insertion order.".
trie_gen(Trie, Key) :- trie_gen(Trie, Key, _).

:- pred trie_keys(+Trie, -Keys) # "@var{Keys} is the list of all keys in
   @var{Trie}, in insertion order.".
trie_keys(Trie, Keys) :- findall(K, trie_gen(Trie, K), Keys).

:- doc(bug, "@pred{trie_destroy/1} reclaims the whole trie structure -- key/value
   @em{nodes}, the key index, and (at @em{wide} levels) the hash headers and bucket
   arrays -- to free lists reused by later tries. The only residue left for
   @pred{abolish_all_tables/0} is the two per-trie root nodes.").
