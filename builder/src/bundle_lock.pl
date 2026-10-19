:- module(_, [], [assertions, regtypes, isomodes, unittestdecls]).

:- doc(title,  "Lock files").
:- doc(author, "The Ciao Development Team").

:- doc(module, "A @em{lock file} pins the commits of bundles, so that
   fetching them (see @lib{bundle_fetch}) gives always the same
   sources. It contains Prolog terms (it is only read, never loaded
   as code):

@begin{verbatim}
% ciao-lock
lock_version(1).
bundle(ciaopp, '9b1c4e0a2f...').
bundle(mylib, 'a1b2c3d4e5...', [origin('git@@host:me/mylib.git')]).
@end{verbatim}

   @tt{lock_version(1)} comes first. Each @tt{bundle(Name, Commit)}
   or @tt{bundle(Name, Commit, Opts)} pins bundle @var{Name} to
   @var{Commit} (a full commit id). The option @tt{origin(Alias)}
   says where to fetch it from (a bundle alias, as for @tt{ciao get});
   by default, the default origin of the bundle. Anything else is an
   error. Lock files are written one term per line, with bundles
   sorted by name, so that the difference of two lock files names the
   bundles that moved.").

:- use_module(engine(stream_basic)).
:- use_module(library(read), [read/2]).
:- use_module(library(lists), [member/2]).
:- use_module(library(sort), [sort/2]).
:- use_module(library(format), [format/2]).
:- use_module(library(stream_utils), [open_output/2, close_output/1]).

:- export(lock_entry/1).
:- regtype lock_entry(E) # "@var{E} is
   @tt{lock(Name, Commit, Origin)}, where @var{Origin} is
   @tt{default} or a bundle alias.".

lock_entry(lock(Name, Commit, Origin)) :-
    atm(Name), atm(Commit), atm(Origin).

% ---------------------------------------------------------------------------

:- export(lock_read/2).
:- pred lock_read(+File, -Entries) :: atm * list(lock_entry)
   # "Read the lock file @var{File}. Throws an error if it is not a
   valid lock file.".

lock_read(File, Entries) :-
    catch(read_terms_file(File, Terms), E,
          throw(error_msg("Cannot read lock file ~w: ~w", [File, E]))),
    catch(lock_terms(Terms, Entries), error_msg(Fmt, Args),
          throw(error_msg("Lock file ~w: "||Fmt, [File|Args]))).

read_terms_file(File, Terms) :-
    open(File, read, S),
    read_terms(S, Terms),
    close(S).

read_terms(S, Terms) :-
    read(S, T),
    ( T = end_of_file -> Terms = []
    ; Terms = [T|Terms0],
      read_terms(S, Terms0)
    ).

:- export(lock_terms/2).
:- pred lock_terms(+Terms, -Entries) :: list * list(lock_entry)
   # "@var{Entries} are the entries of a lock file with terms
   @var{Terms}. Throws an error if they are not valid.".

:- test lock_terms(Ts, Es)
   : (Ts = [lock_version(1),
            bundle(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2'),
            bundle(mylib, 'a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e7f8a9b0',
                   [origin('git@host:me/mylib.git')])])
   => (Es = [lock(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2', default),
             lock(mylib, 'a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e7f8a9b0',
                  'git@host:me/mylib.git')]).
:- test lock_terms(Ts, Es) : (Ts = [lock_version(1)]) => (Es = []).
:- test lock_terms(Ts, Es) : (Ts = [lock_version(1),
            bundle(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2', [])])
   => (Es = [lock(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2', default)]).
:- test lock_terms(Ts, _) : (Ts = []) + exception(error_msg(_, _)).
:- test lock_terms(Ts, _) : (Ts = [lock_version(2)]) + exception(error_msg(_, _)).
:- test lock_terms(Ts, _)
   : (Ts = [bundle(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2'), lock_version(1)])
   + exception(error_msg(_, _)).
:- test lock_terms(Ts, _) : (Ts = [lock_version(1), bundle(lpdoc, master)])
   + exception(error_msg(_, _)).
:- test lock_terms(Ts, _) : (Ts = [lock_version(1), bundle(lpdoc, 'D3E4F5A6B7C8D9E0F1A2B3C4D5E6F7A8B9C0D1E2')])
   + exception(error_msg(_, _)).
:- test lock_terms(Ts, _)
   : (Ts = [lock_version(1),
            bundle(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2', [branch(dev)])])
   + exception(error_msg(_, _)).
:- test lock_terms(Ts, _)
   : (Ts = [lock_version(1),
            bundle(lpdoc, 'd3e4f5a6b7c8d9e0f1a2b3c4d5e6f7a8b9c0d1e2'),
            bundle(lpdoc, 'a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e7f8a9b0')])
   + exception(error_msg(_, _)).
:- test lock_terms(Ts, _) : (Ts = [lock_version(1), foo(bar)])
   + exception(error_msg(_, _)).

lock_terms([lock_version(V)|Terms], Entries) :- !,
    ( V == 1 -> true
    ; throw(error_msg("unsupported lock_version(~w) (this Ciao reads version 1)", [V]))
    ),
    lock_entries(Terms, [], Entries).
lock_terms(_, _) :-
    throw(error_msg("it must start with lock_version(1)", [])).

% (Seen: names of the bundles before)
lock_entries([], _, []).
lock_entries([T|Ts], Seen, [E|Es]) :-
    lock_entry_term(T, E),
    E = lock(Name, _, _),
    ( member(Name, Seen) ->
        throw(error_msg("bundle ~w appears twice", [Name]))
    ; true
    ),
    lock_entries(Ts, [Name|Seen], Es).

lock_entry_term(T, E) :-
    ( T = bundle(Name, Commit) -> Opts = []
    ; T = bundle(Name, Commit, Opts) -> true
    ; throw(error_msg("unknown term ~q", [T]))
    ),
    ( atom(Name) -> true
    ; throw(error_msg("bad bundle name in ~q", [T]))
    ),
    ( is_commit_id(Commit) -> true
    ; throw(error_msg("bad commit id in ~q (a full commit id is needed)", [T]))
    ),
    lock_origin(Opts, T, Origin),
    E = lock(Name, Commit, Origin).

lock_origin([], _, default) :- !.
lock_origin([origin(Origin)], _, Origin) :- atom(Origin), !.
lock_origin(_, T, _) :-
    throw(error_msg("bad options in ~q (only [origin(Alias)] is allowed)", [T])).

:- export(is_commit_id/1).
:- pred is_commit_id(X) # "@var{X} is a full commit id (an atom of
   40 lowercase hexadecimal digits).".

is_commit_id(X) :-
    atom(X),
    atom_codes(X, Cs),
    hex_digits(Cs, 0, 40).

hex_digits([], N, N).
hex_digits([C|Cs], N0, N) :-
    ( C >= 0'0, C =< 0'9 -> true ; C >= 0'a, C =< 0'f ),
    N1 is N0 + 1,
    hex_digits(Cs, N1, N).

% ---------------------------------------------------------------------------

% (commit ids are always quoted, as in the documented format, although
% those that start with a letter would be atoms without quotes)
:- export(lock_write/2).
:- pred lock_write(+File, +Entries) :: atm * list(lock_entry)
   # "Write @var{Entries} to lock file @var{File} (one term per line,
   bundles sorted by name).".

lock_write(File, Entries) :-
    sort(Entries, Sorted),
    open_output(File, Out),
    format("% ciao-lock~nlock_version(1).~n", []),
    write_entries(Sorted),
    close_output(Out).

write_entries([]).
write_entries([lock(Name, Commit, Origin)|Es]) :-
    ( Origin = default ->
        format("bundle(~q, '~w').~n", [Name, Commit])
    ; format("bundle(~q, '~w', [origin(~q)]).~n", [Name, Commit, Origin])
    ),
    write_entries(Es).
