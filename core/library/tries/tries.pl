:- module(tries, [
    trie_new/1,
    is_trie/1,
    trie_destroy/1,
    trie_insert/2,
    trie_insert_new/2,
    trie_id/2, trie_insert_new_id/2,
    trie_key_put/2, trie_key_new/2, trie_key_add/3, trie_key_gen_unify/2, trie_key_clear/0,
    trie_key_lookup/3, trie_key_insert/3, trie_key_count/2, trie_key_destroy_all/0,
    trie_key_sf/2,
    trie_key_skel_lookup/5, trie_key_skel_insert/5, trie_key_skel_enter/6,
    trie_insert/3,
    trie_lookup/3,
    trie_contains/2,
    trie_count/2,
    trie_nth/3,
    trie_gen/2,
    trie_gen/3,
    trie_gen_unify/2,
    trie_keys/2
], [assertions, isomodes, foreign_interface]).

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

   @section{Implementation} A thin Prolog wrapper over the engine's term-trie
   store (@tt{eng_trie_store.c}): the handle is a @tt{'$trie'/2} term validated
   by functor and label (as a stream is).

   The trie algorithm is shared with @lib{tabling}'s answer store, in the
   engine (@tt{eng_tries.c}), but the stores are not: each client passes its
   own arena and roots. Loading this module does @em{not} pull in the tabling
   engine and does not depend on @tt{core:tabled_execution}; it needs the
   engine built with @tt{core:tries=yes} (the default), and in one built
   without it its first call raises an existence error.
").

:- use_module(library(between), [between/3]).
:- use_module(library(aggregates), [findall/3]).

% ---------------------------------------------------------------------------
% Engine primitives (eng_trie_store.c, under USE_ENG_TRIE_STORE)

:- impl_defined('$trie_new'/1).
:- impl_defined('$trie_is'/1).
:- impl_defined('$trie_destroy'/1).
:- impl_defined('$trie_id'/2).
:- impl_defined('$trie_gen_unify_nd'/2).
:- impl_defined(trie_key_gen_unify/2).
:- impl_defined('$trie_key_lookup'/3).
:- impl_defined('$trie_key_insert'/3).
:- impl_defined('$trie_key_count'/2).
:- impl_defined('$trie_key_destroy_all'/0).
:- impl_defined('$trie_key_put'/2).
:- impl_defined('$trie_key_new'/2).
:- impl_defined('$trie_key_clear'/0).
:- impl_defined('$trie_add_id'/3).
:- impl_defined('$trie_add'/3).
:- impl_defined('$trie_put'/4).
:- impl_defined('$trie_lookup'/3).
:- impl_defined('$trie_contains'/2).
:- impl_defined('$trie_count'/2).
:- impl_defined('$trie_gen_nd'/3).
:- impl_defined('$trie_gen_keys_nd'/2).
:- impl_defined('$trie_nth'/4).
:- impl_defined(trie_key_add/3).
:- impl_defined(trie_key_sf/2).
:- impl_defined(trie_key_skel_lookup/5).
:- impl_defined(trie_key_skel_insert/5).
:- impl_defined(trie_key_skel_enter/6).

:- trust pred '$trie_new'(-Trie)
   # "Create a fresh empty trie; Trie is its handle.".
:- trust pred '$trie_is'(+Trie)
   # "Semidet: succeed iff Trie is a valid (undestroyed) trie handle.".
:- trust pred '$trie_destroy'(+Trie)
   # "Free Trie's nodes to the reuse lists and invalidate the handle.".
:- trust pred '$trie_id'(+Trie, -Id)
   # "@var{Id} is a small integer naming @var{Trie}, stable for its lifetime.".
:- trust pred '$trie_gen_unify_nd'(+Trie, ?Term)
   # "Nondeterministic: unify @var{Term} with each key, oldest first.".
:- trust pred trie_key_gen_unify(+Key, ?Term)
   # "As @pred{'$trie_gen_unify_nd'/2}, naming the trie by its registered key.".
:- trust pred '$trie_key_lookup'(+Key, +Term, -Value)
   # "As @pred{'$trie_lookup'/3}, naming the trie by its registered key.".
:- trust pred '$trie_key_insert'(+Key, +Term, +Value)
   # "As @pred{'$trie_put'/4} without IsNew, naming the trie by its registered key.".
:- trust pred '$trie_key_count'(+Key, -N)
   # "As @pred{'$trie_count'/2}, naming the trie by its registered key.".
:- trust pred '$trie_key_destroy_all'
   # "Destroy every registered trie and drop the registrations.".
:- trust pred '$trie_key_put'(+Key, +Trie)
   # "Register @var{Trie} under integer @var{Key}.".
:- trust pred '$trie_key_clear'
   # "Drop every key-to-trie registration.".
:- trust pred '$trie_add_id'(+Id, +Key, -IsNew)
   # "As @pred{'$trie_add'/3} but names the trie by id, so the handle term is
      never rebuilt. Fails on an id that is not live.".
:- trust pred '$trie_add'(+Trie, +Key, -IsNew)
   # "Set-insert Key. IsNew is 1 if it was absent, 0 if already present;
      a present key keeps whatever value '$trie_put' gave it.".
:- trust pred '$trie_put'(+Trie, +Key, +Value, -IsNew)
   # "Map Key to Value, overwriting. IsNew is 1 iff Key was absent.".
:- trust pred '$trie_lookup'(+Trie, +Key, -Value)
   # "Semidet: rebuild Key's Value; fail if Key is absent. Does not create
      nodes, so a miss does not grow the trie.".
:- trust pred '$trie_contains'(+Trie, +Key)
   # "Semidet: succeed iff Key is present. Does not create nodes.".
:- trust pred '$trie_count'(+Trie, -N)
   # "N is the number of distinct keys.".
:- trust pred '$trie_gen_nd'(+Trie, -Key, -Value)
   # "Enumerate the trie on backtracking, in insertion order.  A snapshot:
      entries added during the walk are not seen.".
:- trust pred '$trie_gen_keys_nd'(+Trie, -Key)
   # "As @pred{'$trie_gen_nd'/3} but does not rebuild the value term, which for
      a trie used as a set is always @tt{true}.".
:- trust pred '$trie_nth'(+Trie, +I, -Key, -Value)
   # "Semidet: the I'th (0-based) Key and Value in insertion order.".

:- pred trie_new(-Trie) # "Create a fresh empty trie.".
trie_new(Trie) :- '$trie_new'(Trie).

:- pred is_trie(Trie) # "Succeed iff @var{Trie} is a valid, not-yet-destroyed
   trie handle.".
is_trie(Trie) :- '$trie_is'(Trie).

:- pred trie_destroy(+Trie) # "Invalidate @var{Trie}'s handle and reclaim its
   memory (returned to free lists and reused by later tries); further use of the
   handle fails cleanly (never corrupts).  The nodes, the key index and the
   hash levels go to free lists that later tries reuse, and the handle, with
   its two empty roots, to a pool: making and destroying tries in a loop runs
   in bounded memory.".
trie_destroy(Trie) :- '$trie_destroy'(Trie).

:- pred trie_insert(+Trie, +Key) # "Set-insert @var{Key} (variant dedup). Always
   succeeds; a duplicate is a no-op and does not overwrite a value @var{Key} may
   carry from @pred{trie_insert/3}.".
trie_insert(Trie, Key) :- '$trie_add'(Trie, Key, _).

:- pred trie_insert_new(+Trie, +Key) # "Set-insert @var{Key} and succeed @em{iff}
   it was not already present. The seen-set primitive: fails, without changing
   @var{Trie}, when @var{Key} is already there.".
trie_insert_new(Trie, Key) :- '$trie_add'(Trie, Key, 1).

:- pred trie_id(+Trie, -Id) # "@var{Id} is a small integer naming @var{Trie},
   stable for its lifetime, for a client that keeps tries in an
   integer-keyed structure and would otherwise rebuild the handle term before
   every operation.".
trie_id(Trie, Id) :- '$trie_id'(Trie, Id).

:- pred trie_insert_new_id(+Id, +Key) # "As @pred{trie_insert_new/2}, naming
   the trie by @pred{trie_id/2}'s integer instead of its handle.".
trie_insert_new_id(Id, Key) :- '$trie_add_id'(Id, Key, 1).

:- pred trie_key_put(+Key, +Trie) # "Register @var{Trie} under the
   non-negative integer @var{Key}, so @pred{trie_key_add/3} can reach it
   without the caller keeping its own key-to-trie map.".
trie_key_put(Key, Trie) :- '$trie_key_put'(Key, Trie).

:- pred trie_key_new(+Key, -Trie) # "Create a fresh TABLE trie and register it
   under @var{Key}, as @pred{trie_new/1} + @pred{trie_key_put/2} would.  Table
   tries share one arena that @pred{trie_key_destroy_all/0} frees in one go --
   native tabling's @tt{abolish_all_tables} shape -- so their teardown does not
   walk their nodes, and all of them die there whether or not they are still
   registered.".
trie_key_new(Key, Trie) :- '$trie_key_new'(Key, Trie).

:- trust pred trie_key_add(+Key, +Term, -IsNew)
   # "Set-insert @var{Term} into the
   trie registered under @var{Key}; @var{IsNew} is 1 if it was not there.
   FAILS when no trie is registered for @var{Key} -- a caller must be able to
   tell that apart from @var{IsNew}=0, and both are ordinary control flow.".

% Defined directly in C, like trie_key_add/3: it runs once per answer on a
% tabling client's consumer path.
:- trust pred trie_key_sf(+Key, +Skel)
   # "Store @var{Key}'s entries as the VALUES of @var{Skel}'s arguments, in
      native tabling's answer format (N nodes, no head token, every level
      discriminating) instead of as the @var{Skel} term.  Must be called before
      the first entry; fails for arity 0 or if the trie already has entries.".

% Defined directly in C, like trie_key_add/3: these run once per tabled call.
:- trust pred trie_key_skel_lookup(+Key, +Term, -Value, -Skel, -NAttrs)
   # "As @pred{trie_key_lookup/3}, and additionally the SKELETON of @var{Term}:
   @tt{ret(V1..Vn)} over @var{Term}'s distinct variables in first-occurrence
   order -- the caller's own variable cells, so binding them binds
   @var{Term} -- or the atom @tt{ret} when @var{Term} is ground.

   This is the substitution factor @cite{ramakrishnan99:efficient-access}
   that a variant-tabling scheduler stores answers as (native tabling's
   @tt{struct sf}), and it costs nothing extra: @pred{put_trie/3} and
   @pred{find_trie/3} number those variables as they walk anyway.

   @var{NAttrs} counts the attributed variables the walk saw. They are NOT in
   the skeleton, because no client consumes them yet: a caller seeing
   @var{NAttrs} > 0 must keep whole-answer storage for that table rather than
   drop the attributes silently.".
:- trust pred trie_key_skel_insert(+Key, +Term, +Value, -Skel, -NAttrs)
   # "As @pred{trie_key_insert/3}, also handing back the skeleton and the
   attributed-variable count, exactly as @pred{trie_key_skel_lookup/5}.".

:- pred trie_key_clear # "Forget every key-to-trie registration. The tries
   themselves are the caller's to destroy.".
trie_key_clear :- '$trie_key_clear'.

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

:- pred trie_nth(+Trie, +I, ?Key) # "@var{Key} is the @var{I}-th key (from
   0) in @var{Trie}, in insertion order, found in constant time.  Fails if
   @var{Trie} has fewer keys.".
trie_nth(Trie, I, Key) :- '$trie_nth'(Trie, I, Key, _).

:- pred trie_gen(+Trie, ?Key, ?Value) # "Enumerate, on backtracking, each
   @var{Key} and its @var{Value} in @var{Trie} in insertion order (the snapshot
   is the trie's size at call time).".
trie_gen(Trie, Key, Value) :- '$trie_gen_nd'(Trie, Key, Value).

:- pred trie_gen(+Trie, ?Key) # "Enumerate, on backtracking, each @var{Key} in
   @var{Trie} in insertion order.".
trie_gen(Trie, Key) :- '$trie_gen_keys_nd'(Trie, Key).

:- pred trie_gen_unify(+Trie, ?Term) # "Enumerate @var{Trie}'s keys in
   insertion order (a snapshot, like @pred{trie_gen/2}), unifying each with
   @var{Term} and skipping the ones that do not match.

   Same answers as @tt{trie_gen(Trie,K), Term = K}, but a FLAT key -- a
   functor with atomic constant arguments, or a bare constant -- is matched
   against @var{Term} directly from the trie path, without being rebuilt on
   the heap first (the idea of answer tries compiled to code
   @cite{ramakrishnan99:efficient-access}, without the compiler).

   Anything else -- variables in the key, blobs, the comma/list flattenings,
   a very deep path -- falls back to rebuild-then-unify, which is what the
   caller did anyway.".
trie_gen_unify(Trie, Term) :- '$trie_gen_unify_nd'(Trie, Term).

:- pred trie_key_gen_unify(+Key, ?Term) # "As @pred{trie_gen_unify/2}, for the
   trie registered under @var{Key} by @pred{trie_key_put/2}. FAILS when no trie
   is registered for @var{Key}.".
% Defined directly in C, like trie_key_add/3: it is on tabling's answer path.

:- pred trie_key_lookup(+Key, +Term, -Value) # "As @pred{trie_lookup/3}, for the
   trie registered under @var{Key} by @pred{trie_key_put/2}. FAILS when no trie
   is registered for @var{Key}.".
trie_key_lookup(Key, Term, Value) :- '$trie_key_lookup'(Key, Term, Value).

:- pred trie_key_insert(+Key, +Term, +Value) # "As @pred{trie_insert/3}, for the
   trie registered under @var{Key}. FAILS when no trie is registered for
   @var{Key}.".
trie_key_insert(Key, Term, Value) :- '$trie_key_insert'(Key, Term, Value).

:- pred trie_key_count(+Key, -N) # "As @pred{trie_count/2}, for the trie
   registered under @var{Key}. FAILS when no trie is registered for @var{Key}.".
trie_key_count(Key, N) :- '$trie_key_count'(Key, N).

:- pred trie_key_destroy_all # "Destroy every trie registered by
   @pred{trie_key_put/2} and every trie made by @pred{trie_key_new/2}, and forget
   the registrations: @pred{trie_key_clear/0} plus a @pred{trie_destroy/1} of
   each.".
trie_key_destroy_all :- '$trie_key_destroy_all'.

:- pred trie_keys(+Trie, -Keys) # "@var{Keys} is the list of all keys in
   @var{Trie}, in insertion order.".
trie_keys(Trie, Keys) :- findall(K, trie_gen(Trie, K), Keys).
