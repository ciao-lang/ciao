:- module(stream_basic, [], [noprelude, assertions, nortchecks, isomodes]).

:- doc(title, "Basic file/stream handling").

:- doc(author, "Daniel Cabeza").
:- doc(author, "Mats Carlsson").

:- doc(module,"This module provides basic predicates for handling
   files and streams, in order to make input/output on them.

   @section{Text and binary streams}

   A text stream allows character input/output (e.g.,
   @pred{get_code/2}; characters are read and written in UTF-8) and a
   binary stream byte input/output (e.g., @pred{get_byte/2}); the
   other kind is a permission error.  A text stream may also allow
   byte input/output on the same bytes (property @tt{bytes(true)}),
   for formats that mix text and bytes (e.g., HTTP messages).

   Streams opened by @pred{open/3} with no type option, and the
   standard streams (@tt{user_input}, @tt{user_output},
   @tt{user_error}), are text streams that do not allow bytes, as ISO
   says.  Byte input/output is asked for with @tt{type(binary)} or
   @tt{bytes(true)} at @pred{open/4}, or with
   @tt{set_stream(@var{S}, bytes(true))} on a stream that is already
   open (e.g., a standard stream).  The streams made by other
   libraries (pipes of @lib{process}, sockets, memory streams) are
   text streams that allow bytes.").

:- use_module(engine(basiccontrol)).
:- use_module(engine(term_basic)).
:- use_module(engine(term_typing)).
:- use_module(engine(exceptions)).
:- use_module(engine(atomic_basic)).
:- use_module(engine(term_compare)).

:- if(defined(optim_comp)).
:- '$native_include_c_source'(.(stream_basic)).
:- endif.

:- if(defined(optim_comp)).
:- export('$open'/3). % internal predicate, really export?
:- '$props'('$open'/3, [impnat=cbool(prolog_open)]).
:- else.
:- use_module(engine(internals), ['$open'/3]).
:- endif.
:- use_module(engine(internals), ['$absolute_file_name_checked'/7,
    '$absolute_file_name_opts'/3]).

% ---------------------------------------------------------------------------
:- export(open/3).
:- doc(open(File, Mode, Stream), "Open @var{File} with mode
   @var{Mode} and return in @var{Stream} the stream associated with the
   file.  No extension is implicit in @var{File}.  The stream is a text
   stream that does not allow byte input/output (see
   @pred{open_option_list/1} for the other kinds).").

:- pred open(+sourcename, +io_mode, ?stream) + (iso, native)
   # "Normal use.".

:- pred open(+int, +io_mode, ?stream) # "In the special case that
   @var{File} is an integer, it is assumed to be a file descriptor
   passed to Prolog from a foreign function call. The file descriptor
   is connected to a Prolog stream (invoking the C POSIX function
   @tt{fdopen()}) which is unified with @var{Stream}.".

% ---------------------------------------------------------------------------
:- export(open/4).
:- doc(open(File, Mode, Stream, Options), "Same as
   @tt{open(@var{File}, @var{Mode}, @var{Stream})} with options @var{Options}.
   See the definition of @pred{open_option_list/1} for details.").

:- pred open(+sourcename, +io_mode, ?stream, +open_option_list) + native.

open(FileName, Mode, S) :-
    open_internal(FileName, Mode, S, [], 3).

open(FileName, Mode, S, Opts) :-
    open_internal(FileName, Mode, S, Opts, 4).

% open/N (Opts: [] for open/3)
open_internal(FileName, Mode, S, Opts, N) :-
    var(S),
    atom(FileName),
    nonvar(Mode),
    io_mode(Mode), !,
    open_opts(Opts, Opts, N, '', Codif, open_props(default, default, 0, default, []), Props),
    Props = open_props(TypeOpt, BytesOpt, EofAction, Reposition, Aliases),
    open_type_code(TypeOpt, BytesOpt, Type, N),
    sub_atom(Mode, 0, 1, M),
    atom_concat(M, Codif, MCodif),
    ( integer(FileName) -> AbsoluteFileName=FileName
    ; absolute_file_name(FileName, '', '', '.', AbsoluteFileName, _, _)
    ),
    '$open'(AbsoluteFileName, MCodif, S),
    open_set_props(S, Type, EofAction, Reposition, Aliases, N).
open_internal(_, _, S, _, N) :- nonvar(S), !,
    throw(error(uninstantiation_error(S), open/N-3)).
open_internal(FileName, _, _, _, N) :- var(FileName), !,
    throw(error(instantiation_error, open/N-1)).
open_internal(_, Mode, _, _, N) :- var(Mode), !,
    throw(error(instantiation_error, open/N-2)).
open_internal(_, Mode, _, _, N) :- \+ atom(Mode), !,
    throw(error(type_error(atom, Mode), open/N-2)).
open_internal(_, Mode, _, _, N) :- \+ io_mode(Mode), !,
    throw(error(domain_error(io_mode, Mode), open/N-2)).
open_internal(FileName, _, _, _, N) :-
    throw(error(domain_error(source_sink, FileName), open/N-1)).

% Check the options Opts (all of them: AllOpts) of open/N: the codes
% for the lock options (Codif), and the stream properties (open_props/5:
% the type and bytes options given (or default), eof_action as in
% '$stream_props'/4, reposition true, false or default, and the
% aliases)
open_opts(Opts, _, N, _, _, _, _) :- var(Opts), !,
    throw(error(instantiation_error, open/N-4)).
open_opts([], _, _, Codif, Codif, Props, Props) :- !.
open_opts([Opt|Opts], AllOpts, N, Codif0, Codif, Props0, Props) :- !,
    ( var(Opt) ->
        throw(error(instantiation_error, open/N-4))
    ; open_iso_opt(Opt, Props0, Props1, N) ->
        Codif1 = Codif0
    ; codif_opt(Opt, Codif0, Codif1) ->
        Props1 = Props0
    ; throw(error(domain_error(stream_option, Opt), open/N-4))
    ),
    open_opts(Opts, AllOpts, N, Codif1, Codif, Props1, Props).
open_opts(_, AllOpts, N, _, _, _, _) :-
    throw(error(type_error(list, AllOpts), open/N-4)).

open_iso_opt(type(T), open_props(_, B, E, R, As), open_props(T, B, E, R, As), _) :-
    nonvar(T), stream_type(T), !.
open_iso_opt(bytes(B), open_props(T, _, E, R, As), open_props(T, B, E, R, As), _) :-
    ( B == true ; B == false ), !.
open_iso_opt(eof_action(E), open_props(T, B, _, R, As), open_props(T, B, E1, R, As), _) :-
    open_eof_action(E, E1).
open_iso_opt(reposition(R), open_props(T, B, E, _, As), open_props(T, B, E, R, As), _) :-
    ( R == true ; R == false ), !.
open_iso_opt(encoding(C), Props, Props, _) :-
    C == utf8, !. % (the only encoding)
open_iso_opt(alias(A), open_props(T, B, E, R, As), open_props(T, B, E, R, [A|As]), N) :-
    atom(A),
    ( '$stream_alias_taken'(A) ->
        throw(error(permission_error(open, source_sink, alias(A)), open/N-4))
    ; true
    ).

% The type code of a stream opened with the type and bytes options
% TypeOpt and BytesOpt (default if not given: an enforced text stream)
open_type_code(binary, false, _, N) :- !,
    throw(error(domain_error(stream_option, bytes(false)), open/N-4)).
open_type_code(TypeOpt, BytesOpt, Type, _) :-
    ( TypeOpt == default -> T = text ; T = TypeOpt ),
    ( BytesOpt == default -> B = false ; B = BytesOpt ),
    ( type_code(T, B, Type0) -> Type = Type0
    ; type_code(T, _, Type) % (binary: bytes(true) always)
    ).

open_eof_action(E, Code) :- nonvar(E), eof_action_code(E, Code).

% The type code (as in '$stream_props'/4, STREAM_TYPE_* in C) of the
% type and bytes properties (for each type, the first is the one that
% type(T) alone gives)
type_code(text, false, 1).
type_code(text, true, 0).
type_code(binary, true, 2).

eof_action_code(error, 0).
eof_action_code(eof_code, 1).
eof_action_code(reset, 2).

'$stream_alias_taken'(A) :- current_stream(_, _, A), !.
'$stream_alias_taken'(user).
'$stream_alias_taken'(user_input).
'$stream_alias_taken'(user_output).
'$stream_alias_taken'(user_error).

% Set the properties of the stream S just opened.  Asking for
% reposition(true) on a stream that cannot be repositioned closes it
% and raises an error; without the option, the stream is
% repositionable if its device is.
open_set_props(S, Type, EofAction, Reposition, Aliases, N) :-
    ( stream_is_repositionable(S) -> Device = 1 ; Device = 0 ),
    ( Reposition == true, Device == 0 ->
        close(S),
        throw(error(permission_error(open, source_sink, reposition(true)), open/N-4))
    ; Reposition == false -> R = 0
    ; R = Device
    ),
    '$stream_set_props'(S, Type, EofAction, R),
    open_add_aliases(Aliases, S, N).

open_add_aliases([], _, _).
open_add_aliases([A|As], S, N) :-
    ( '$stream_add_alias'(S, A) -> true
    ; % (taken meanwhile, or given twice)
      close(S),
      throw(error(permission_error(open, source_sink, alias(A)), open/N-4))
    ),
    open_add_aliases(As, S, N).

codif_opt(V, _, _) :- var(V), !, fail.
codif_opt(lock, _, b) :- !.
codif_opt(lock_nb, _, l) :- !.
/* SWI options */
codif_opt(lock(Mode), _, Codif) :- !,
    open_lock_mode(Mode, M),
    atom_concat(b,M,Codif).
codif_opt(lock_nb(Mode), _, Codif) :- !,
    open_lock_mode(Mode, M),
    atom_concat(l,M,Codif).

open_lock_mode(read, r).
open_lock_mode(shared, r).
open_lock_mode(write, w).
open_lock_mode(exclusive, w).

% ---------------------------------------------------------------------------
:- export(io_mode/1).
:- doc(io_mode/1, "Can have the following values:
   @begin{description}

   @item{@tt{read}} Open the file for input.

   @item{@tt{write}} Open the file for output.  The file is created if
   it does not already exist, the file will otherwise be truncated.

   @item{@tt{append}} Open the file for output.  The file is created if
   it does not already exist, the file will otherwise be appended to.

   @end{description}").


:- prop io_mode(M) + regtype # "@var{M} is an opening mode ('read',
    'write' or 'append').".

io_mode(read).
io_mode(write).
io_mode(append).

% ---------------------------------------------------------------------------
% Memory streams

:- doc(bug, "@pred{open_buf_read/2} and @pred{buf_stream_contents/2}
   are byte oriented, exactly as a file stream is: each element is in
   0..255 and any character encoding is applied by the layers above,
   not here.").

:- export(open_buf_read/2).
:- doc(open_buf_read(Bytes, Stream), "Open an input stream over the
   in-memory buffer @var{Bytes} (a list of bytes).  The list is copied,
   so the stream is unaffected by later changes to it.  @var{Stream}
   must be closed with @pred{close/1} as usual.

   To read several terms from one buffer, open it once and call
   @pred{read_term/3} repeatedly on the resulting stream.").
:- trust pred open_buf_read(+list(int), ?stream) + native.
:- if(defined(optim_comp)).
:- '$props'(open_buf_read/2, [impnat=cbool(prolog_open_buf_read)]).
:- else.
:- impl_defined(open_buf_read/2).
:- endif.

:- export(open_buf_write/1).
:- doc(open_buf_write(Stream), "Open an output stream over a fresh,
   empty in-memory buffer.  Recover what has been written with
   @pred{buf_stream_contents/2}; note that @pred{close/1} releases the
   buffer, so the contents must be read out before closing.").
:- trust pred open_buf_write(?stream) + native.
:- if(defined(optim_comp)).
:- '$props'(open_buf_write/1, [impnat=cbool(prolog_open_buf_write)]).
:- else.
:- impl_defined(open_buf_write/1).
:- endif.

:- export(open_buf_pipe/2).
:- doc(open_buf_pipe(In, Out), "Open a pipe in memory: what is written
   on the output stream @var{Out} is read, in order and only once, from
   the input stream @var{In}.  Reading all that was written is the end
   of the stream only once @var{Out} is closed; until then, a read that
   finds no data calls the feeder of the pipe (see
   @pred{set_pipe_feeder/2}) and reads again, and is a permission error
   if it has none, since nothing else can write while it waits.
   @pred{input_wait/2} on @var{In} succeeds at once if there is data or
   @var{Out} is closed; otherwise it calls the feeder with its time
   limit, if there is one, and fails at once if not.  The bytes read
   are dropped from memory (the pipe holds at most about twice what is
   unread); the pipe cannot be repositioned.").
:- trust pred open_buf_pipe(?stream, ?stream) + native.
:- if(defined(optim_comp)).
:- '$props'(open_buf_pipe/2, [impnat=cbool(prolog_open_buf_pipe)]).
:- else.
:- impl_defined(open_buf_pipe/2).
:- endif.

:- export(set_pipe_feeder/2).
:- doc(set_pipe_feeder(In, Pred), "@var{Pred} (a predicate spec
   @tt{Name/2}) gets more data for the memory pipe whose reader end is
   @var{In} (see @pred{open_buf_pipe/2}; the terminal is one in a
   WebAssembly engine).  A read that finds the pipe empty, its writer
   end open, calls @tt{Name(In, 0)} and then reads again;
   @pred{input_wait/2} calls @tt{Name(In, TimeOut)} with its time limit
   (microseconds).  It should write on the writer end of the pipe (see
   @pred{pipe_writer/2}), close it, or mark a one-shot end of file; it
   may return without data when the time is up (a read then calls it
   again).  Any data of its own for the pipe is its business (e.g., a
   table from the stream).  It replaces any previous feeder of
   @var{In}.").
:- meta_predicate set_pipe_feeder(?, spec).
:- if(defined(optim_comp)).
:- use_module(engine(hiord_rt), ['$term_to_meta'/2]).
term_to_meta(X, M) :- '$term_to_meta'(X, M).
:- else.
:- use_module(engine(internals), [term_to_meta/2]).
:- endif.
set_pipe_feeder(In, Spec) :-
    ( term_to_meta(Name/2, Spec) -> '$pipe_feeder_set'(In, Name)
    ; throw(error(domain_error(predicate_spec_of_arity_2, Spec), set_pipe_feeder/2-2))
    ).

:- export(set_pipe_drainer/2).
:- doc(set_pipe_drainer(Out, Pred), "@var{Pred} (a predicate spec
   @tt{Name/2}) takes what is written on the memory pipe whose writer
   end is @var{Out} (see @pred{open_buf_pipe/2}): @tt{Name(Out, false)}
   is called after each @pred{flush_output/1} of @var{Out}, and
   @tt{Name(Out, true)} when it is closed, before it closes.  It reads
   the pipe from its reader end, as a feeder (see
   @pred{set_pipe_feeder/2}) writes on its writer end.  It replaces any
   previous drainer of @var{Out}.").
:- meta_predicate set_pipe_drainer(?, spec).
set_pipe_drainer(Out, Spec) :-
    ( term_to_meta(Name/2, Spec) -> '$pipe_drainer_set'(Out, Name)
    ; throw(error(domain_error(predicate_spec_of_arity_2, Spec), set_pipe_drainer/2-2))
    ).

:- export(pipe_writer/2).
:- doc(pipe_writer(In, Out), "@var{Out} is the first writer end of the
   memory pipe whose reader end is @var{In}, if it is open (fails
   otherwise).").
:- trust pred pipe_writer(+stream, ?stream).
pipe_writer(In, Out) :- '$pipe_writer'(In, Out).

% Call the feeder of In with TimeOut, if In is the reader end of a
% memory pipe that has one (fails otherwise; the feeder's own failure
% is ignored, see input_wait/2)
:- use_module(engine(hiord_rt), ['$meta_call'/1]).
:- export('$pipe_feed'/2).
'$pipe_feed'(In, TimeOut) :-
    '$pipe_feeder'(In, Name),
    functor(Goal, Name, 2),
    arg(1, Goal, In),
    arg(2, Goal, TimeOut),
    ( '$meta_call'(Goal) -> true ; true ).

% The wait of a read that finds the pipe S empty, its writer end open
% (see CheckWait() in io_basic.c): its feeder, and then the read is
% called again; an error if it has none (nothing else can write while
% it waits)
:- export('$pipe_wait'/1).
'$pipe_wait'(S) :-
    ( '$pipe_feed'(S, 0) -> true
    ; throw(error(permission_error(input, stream, S), '$pipe_wait'/1))
    ).

% The last call of a flush or a close of Out, the writer end of a
% memory pipe that has a drainer (see PipeDrained() in stream_basic.c)
:- export('$pipe_drain'/2).
'$pipe_drain'(Out, Closed) :-
    '$pipe_drainer'(Out, Name),
    functor(Goal, Name, 2),
    arg(1, Goal, Out),
    arg(2, Goal, Closed),
    '$meta_call'(Goal).

:- if(defined(optim_comp)).
:- '$props'('$pipe_feeder_set'/2, [impnat=cbool(prolog_pipe_feeder_set)]).
:- '$props'('$pipe_feeder'/2, [impnat=cbool(prolog_pipe_feeder)]).
:- '$props'('$pipe_writer'/2, [impnat=cbool(prolog_pipe_writer)]).
:- '$props'('$pipe_drainer_set'/2, [impnat=cbool(prolog_pipe_drainer_set)]).
:- '$props'('$pipe_drainer'/2, [impnat=cbool(prolog_pipe_drainer)]).
:- else.
:- impl_defined('$pipe_feeder_set'/2).
:- impl_defined('$pipe_feeder'/2).
:- impl_defined('$pipe_writer'/2).
:- impl_defined('$pipe_drainer_set'/2).
:- impl_defined('$pipe_drainer'/2).
:- endif.

:- export(buf_stream_contents/2).
:- doc(buf_stream_contents(Stream, Bytes), "@var{Bytes} is the list of
   bytes currently held by the memory stream @var{Stream} (opened by
   @pred{open_buf_read/2} or @pred{open_buf_write/1}).  The stream
   remains usable.  Throws a permission error for any other kind of
   stream.").
:- trust pred buf_stream_contents(+stream, ?list(int)) + native.
:- if(defined(optim_comp)).
:- '$props'(buf_stream_contents/2, [impnat=cbool(prolog_buf_stream_contents)]).
:- else.
:- impl_defined(buf_stream_contents/2).
:- endif.

% ---------------------------------------------------------------------------
:- export(close/1).
:- doc(close(Stream), "Close the stream @var{Stream}.").

:- trust pred close(+stream) => stream + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(close/1, [impnat=cinsnp(prolog_close)]).
:- else.
:- impl_defined(close/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(close/2).
:- doc(close(Stream, Options), "Close the stream @var{Stream}, with
   the options @var{Options} (see @pred{close_option/1}).").

:- pred close(+stream, +list(close_option)) + iso.

close(S, Opts) :-
    close_opts(Opts, Opts, false, Force),
    check_stream(S, close/2-1),
    ( Force == true ->
        % (an error while closing is ignored: the stream is closed)
        catch(close(S), _, true)
    ; close(S)
    ).

close_opts(Opts, _, _, _) :- var(Opts), !,
    throw(error(instantiation_error, close/2-2)).
close_opts([], _, Force, Force) :- !.
close_opts([Opt|Opts], AllOpts, _, Force) :- !,
    ( var(Opt) ->
        throw(error(instantiation_error, close/2-2))
    ; Opt = force(Force1), ( Force1 == true ; Force1 == false ) ->
        true
    ; throw(error(domain_error(close_option, Opt), close/2-2))
    ),
    close_opts(Opts, AllOpts, Force1, Force).
close_opts(_, AllOpts, _, _) :-
    throw(error(type_error(list, AllOpts), close/2-2)).

:- export(close_option/1).
:- prop close_option(O) + regtype
   # "@var{O} is an option of @pred{close/2}: @tt{force(true)} closes
   the stream even if an error is raised while closing it (which is
   then ignored); @tt{force(false)}, the default, does not.".

close_option(force(true)).
close_option(force(false)).

% The stream or alias S exists (else the instantiation, domain or
% existence error of PredArg)
check_stream(S, PredArg) :-
    catch('$stream_props'(S, _, _, _), error(E, _), throw(error(E, PredArg))).

% ---------------------------------------------------------------------------
:- export(stream_property/2).
:- doc(stream_property(Stream, Property), "@var{Property} is a
   property of the open stream @var{Stream} (see
   @pred{stream_prop/1}).  Without @var{Stream}, it enumerates the
   open streams, as stream terms (also the standard ones, whose aliases
   are @tt{user_input}, @tt{user_output} and @tt{user_error}).").

:- pred stream_property(?stream, ?stream_prop) + iso.

stream_property(S, P) :-
    ( var(S) -> true
    ; stream_or_alias_term(S) -> true
    ; throw(error(domain_error(stream, S), stream_property/2-1))
    ),
    ( var(P) -> true
    ; stream_prop_term(P) -> true
    ; throw(error(domain_error(stream_property, P), stream_property/2-2))
    ),
    ( var(S) -> open_stream(S) ; open_or_fail(S, stream_property/2-1) ),
    stream_property_(S, P).

% S is open; fail if it is a closed stream (a query, not an action)
open_or_fail(S, PredArg) :-
    catch('$stream_props'(S, _, _, _), error(E, _), true),
    ( var(E) -> true
    ; E = existence_error(stream, _) -> fail
    ; throw(error(E, PredArg))
    ).

stream_or_alias_term(S) :- functor(S, '$stream', 2), !.
stream_or_alias_term(S) :- atom(S), alias_names_stream(S).

alias_names_stream(A) :- std_stream_alias(A), !.
alias_names_stream(A) :- current_stream(_, _, A), !.

open_stream(S) :- std_stream_alias(A), '$stream_std_alias'(S, A).
open_stream(S) :- current_stream(_, _, S).

stream_prop_term(P) :- functor(P, N, A), stream_prop_name(N, A), !.

stream_prop_name(file_name, 1).
stream_prop_name(mode, 1).
stream_prop_name(input, 0).
stream_prop_name(output, 0).
stream_prop_name(alias, 1).
stream_prop_name(position, 1).
stream_prop_name(end_of_stream, 1).
stream_prop_name(eof_action, 1).
stream_prop_name(reposition, 1).
stream_prop_name(type, 1).
stream_prop_name(bytes, 1).

stream_property_(S, P) :-
    % (a standard stream, also given as a stream term, by its alias)
    ( '$stream_std_alias'(S, Std) -> K = Std ; K = S ),
    stream_mode(K, Mode),
    '$stream_props'(S, Type, EofAction, Reposition),
    stream_prop_of(P, S, K, Mode, Type, EofAction, Reposition).

% (a clause for each property, so that a given property leaves no
% choicepoint)
stream_prop_of(file_name(F), S, _, _, _, _, _) :-
    current_stream(F, _, S), atom(F), F \== [].
stream_prop_of(mode(Mode), _, _, Mode, _, _, _).
stream_prop_of(input, _, _, Mode, _, _, _) :- input_mode(Mode).
stream_prop_of(output, _, _, Mode, _, _, _) :- output_mode(Mode).
stream_prop_of(alias(A), _, K, _, _, _, _) :- stream_alias_of(K, A).
stream_prop_of(position('$stream_position'(CharNo, LineNo, LinePos, ByteNo)),
               S, _, _, _, _, _) :-
    character_count(S, CharNo),
    line_count(S, LineNo),
    line_position(S, LinePos),
    stream_byte_position(S, ByteNo).
stream_prop_of(end_of_stream(E), S, _, _, _, _, _) :-
    '$stream_eos'(S, E0), stream_eos(E0, E).
stream_prop_of(eof_action(E), _, _, _, _, EofAction, _) :-
    code_eof_action(EofAction, E).
stream_prop_of(reposition(R), _, _, _, _, _, Reposition) :-
    ( Reposition == 1 -> R = true ; R = false ).
stream_prop_of(type(T), _, _, _, Type, _, _) :- code_type(Type, T, _).
stream_prop_of(bytes(B), _, _, _, Type, _, _) :- code_type(Type, _, B).

input_mode(read).
input_mode(socket).

output_mode(write).
output_mode(append).
output_mode(socket).

% (type_code/3 and eof_action_code/2, indexed by the code)
code_type(1, text, false).
code_type(0, text, true).
code_type(2, binary, true).

code_eof_action(0, error).
code_eof_action(1, eof_code).
code_eof_action(2, reset).

stream_mode(user_input, M) :- !, M = read.
stream_mode(user_output, M) :- !, M = append.
stream_mode(user_error, M) :- !, M = append.
stream_mode(S, M) :- current_stream(_, M0, S), !, M = M0.

stream_alias_of(S, A) :- std_stream_alias(S), !, A = S.
stream_alias_of(S, A) :- stream_alias_after(S, [], A).

std_stream_alias(user_input).
std_stream_alias(user_output).
std_stream_alias(user_error).

% A is an alias of S after Prev
stream_alias_after(S, Prev, A) :-
    '$stream_next_alias'(S, Prev, A0),
    ( A = A0
    ; stream_alias_after(S, A0, A)
    ).

stream_eos(0, not).
stream_eos(1, at).
stream_eos(2, past).

:- export(stream_prop/1).
:- prop stream_prop(P) + regtype
   # "@var{P} is a property of a stream (see @pred{stream_property/2}):
   @begin{itemize}
   @item @tt{file_name(F)}: the absolute name of its file
   @item @tt{mode(M)}: the mode it was opened with (see @pred{io_mode/1})
   @item @tt{input}, @tt{output}: the direction(s) it is open in
   @item @tt{alias(A)}: one of its aliases (see @pred{open/4})
   @item @tt{position(P)}: its position, for @pred{set_stream_position/2}
   @item @tt{end_of_stream(E)}: @tt{not}, @tt{at} (a read or a peek
     has seen the end) or @tt{past} (a read went past it)
   @item @tt{eof_action(A)}, @tt{reposition(B)}, @tt{type(T)}: as given
     to @pred{open/4} (@tt{type(text)} also for a stream opened with no
     type)
   @item @tt{bytes(B)}: whether byte input/output is allowed on it
     (@tt{true} for binary streams, @tt{false} for text streams unless
     opened or set with @tt{bytes(true)}; see @pred{open/4} and
     the introduction of this module)
   @end{itemize}".

stream_prop(file_name(F)) :- atm(F).
stream_prop(mode(M)) :- io_mode(M).
stream_prop(input).
stream_prop(output).
stream_prop(alias(A)) :- atm(A).
stream_prop(position(_)).
stream_prop(end_of_stream(E)) :- stream_eos_state(E).
stream_prop(eof_action(A)) :- eof_action(A).
stream_prop(reposition(B)) :- bool(B).
stream_prop(type(T)) :- stream_type(T).
stream_prop(bytes(B)) :- bool(B).

% ---------------------------------------------------------------------------
:- export(set_input/1).
:- doc(set_input(Stream), "Set the current input stream to
   @var{Stream}.  A notion of @index{current input stream} is maintained
   by the system, so that input predicates with no explicit stream
   operate on the current input stream.  Initially it is set to
   @tt{user_input}.").

:- trust pred set_input(+stream) => stream + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(set_input/1, [impnat=cbool(prolog_set_input)]).
:- else.
:- impl_defined(set_input/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(current_input/1).
:- doc(current_input(Stream), "Unify @var{Stream} with the
   @concept{current input stream}, as a stream term (also the standard
   input, whose alias is @tt{user_input}).  An alias given as
   @var{Stream} raises no error, but it does not unify with the stream
   term: to check whether the current input is the standard one, use
   @tt{current_input(S), stream_property(S, alias(user_input))}.").

:- trust pred current_input(?stream) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(current_input/1, [impnat=cbool(prolog_current_input)]).
:- else.
:- impl_defined(current_input/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(set_output/1).
:- doc(set_output(Stream), "Set the current output stream to
   @var{Stream}.  A notion of @index{current output stream} is maintained
   by the system, so that output predicates with no explicit stream
   operate on the current output stream.  Initially it is set to
   @tt{user_output}.").

:- trust pred set_output(+stream) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(set_output/1, [impnat=cbool(prolog_set_output)]).
:- else.
:- impl_defined(set_output/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(current_output/1).
:- doc(current_output(Stream), "Unify @var{Stream} with the
   @concept{current output stream}.  The same comment as for
   @pred{current_input/1} applies.").

:- trust pred current_output(?stream) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(current_output/1, [impnat=cbool(prolog_current_output)]).
:- else.
:- impl_defined(current_output/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(character_count/2).
:- doc(character_count(Stream,Count), "@var{Count} characters have
   been read from or written to @var{Stream}.").

:- trust pred character_count(+stream,?int) + native.
:- if(defined(optim_comp)).
:- '$props'(character_count/2, [impnat=cbool(character_count)]).
:- else.
:- impl_defined(character_count/2).
:- endif.

% ---------------------------------------------------------------------------
:- export(line_count/2).
:- doc(line_count(Stream,Count), "@var{Count} lines have been read
   from or written to @var{Stream}.").

:- trust pred line_count(+stream,?int) + native.
:- if(defined(optim_comp)).
:- '$props'(line_count/2, [impnat=cbool(line_count)]).
:- else.
:- impl_defined(line_count/2).
:- endif.

% ---------------------------------------------------------------------------
:- export(line_position/2).
:- doc(line_position(Stream,Count), "@var{Count} characters have
   been read from or written to the current line of @var{Stream}.").

:- trust pred line_position(+stream,?int) + native.
:- if(defined(optim_comp)).
:- '$props'(line_position/2, [impnat=cbool(line_position)]).
:- else.
:- impl_defined(line_position/2).
:- endif.

% ---------------------------------------------------------------------------
% Low-level stream repositioning support (used by set_stream_position/2)
:- export(stream_byte_position/2).
:- doc(stream_byte_position(Stream,ByteNo), "@var{ByteNo} is the current
   byte offset of @var{Stream} (0 if not seekable).").
:- trust pred stream_byte_position(+stream,?int) + native.
:- if(defined(optim_comp)).
:- '$props'(stream_byte_position/2, [impnat=cbool(stream_byte_position)]).
:- else.
:- impl_defined(stream_byte_position/2).
:- endif.

:- export(stream_set_position/5).
:- doc(stream_set_position(Stream,CharNo,LineNo,LinePos,ByteNo), "Seek
   @var{Stream} to byte offset @var{ByteNo}, restoring its character and
   line counters. Fails if @var{Stream} cannot be repositioned.").
:- trust pred stream_set_position(+stream,+int,+int,+int,+int) + native.
:- if(defined(optim_comp)).
:- '$props'(stream_set_position/5, [impnat=cbool(stream_set_position)]).
:- else.
:- impl_defined(stream_set_position/5).
:- endif.

:- export(set_stream_position/2).
:- doc(set_stream_position(Stream, Position), "Set the position of
   @var{Stream} to @var{Position}, a position that
   @pred{stream_property/2} gave for it.  The stream must be
   repositionable (see @pred{open/4}).").

:- pred set_stream_position(+stream, +term) + iso.

set_stream_position(S, Pos) :-
    ( var(S) -> throw(error(instantiation_error, set_stream_position/2-1))
    ; var(Pos) -> throw(error(instantiation_error, set_stream_position/2-2))
    ; true
    ),
    check_stream(S, set_stream_position/2-1),
    ( Pos = '$stream_position'(CharNo, LineNo, LinePos, ByteNo),
      integer(CharNo), integer(LineNo), integer(LinePos), integer(ByteNo) ->
        true
    ; throw(error(domain_error(stream_position, Pos), set_stream_position/2-2))
    ),
    '$stream_props'(S, _, _, Reposition),
    ( Reposition == 1,
      stream_set_position(S, CharNo, LineNo, LinePos, ByteNo) ->
        true
    ; throw(error(permission_error(reposition, stream, S), set_stream_position/2-1))
    ).

:- export(set_stream/2).
:- doc(set_stream(Stream, Property), "Change the property
   @var{Property} of @var{Stream} (see @pred{stream_property/2}):
   @tt{type(T)} makes it a text or a binary stream as @pred{open/4}
   does, and @tt{bytes(B)} allows (@tt{true}) or forbids (@tt{false})
   byte input/output on a text stream.  The standard streams can be
   changed too: they are text streams that do not allow bytes, so a
   program that writes bytes to the standard output does
   @tt{set_stream(user_output, bytes(true))} first.").

:- pred set_stream(+stream, +term).

set_stream(S, P) :-
    ( var(S) -> throw(error(instantiation_error, set_stream/2-1))
    ; var(P) -> throw(error(instantiation_error, set_stream/2-2))
    ; true
    ),
    check_stream(S, set_stream/2-1),
    '$stream_props'(S, Type0, EofAction, Reposition),
    ( set_stream_type(P, Type0, Type) -> true
    ; throw(error(domain_error(stream_option, P), set_stream/2-2))
    ),
    '$stream_set_props'(S, Type, EofAction, Reposition).

% (Type0 to Type, codes as in '$stream_props'/4)
set_stream_type(type(text), _, 1).
set_stream_type(type(binary), _, 2).
set_stream_type(bytes(true), Type0, Type) :-
    ( Type0 == 1 -> Type = 0 ; Type = Type0 ).
set_stream_type(bytes(false), Type0, Type) :-
    Type0 \== 2,
    Type = 1.

:- doc(hide, '$stream_eos'/2).
:- if(defined(optim_comp)).
:- '$props'('$stream_eos'/2, [impnat=cbool(prolog_stream_eos)]).
:- else.
:- impl_defined('$stream_eos'/2).
:- endif.

:- doc(hide, '$stream_props'/4).
:- doc(hide, '$stream_set_props'/4).
:- doc(hide, '$stream_add_alias'/2).
:- doc(hide, '$stream_next_alias'/3).
:- doc(hide, '$stream_std_alias'/2).
% The properties of a stream, as small integers: type 0 (text) or 1
% (binary), eof_action 0 (error), 1 (eof_code) or 2 (reset), reposition
% 0 or 1; its aliases (alias/1 option of open/4).
:- if(defined(optim_comp)).
:- '$props'('$stream_props'/4, [impnat=cbool(prolog_stream_props)]).
:- '$props'('$stream_set_props'/4, [impnat=cbool(prolog_stream_set_props)]).
:- '$props'('$stream_add_alias'/2, [impnat=cbool(prolog_stream_add_alias)]).
:- '$props'('$stream_next_alias'/3, [impnat=cbool(prolog_stream_next_alias)]).
:- '$props'('$stream_std_alias'/2, [impnat=cbool(prolog_stream_std_alias)]).
:- else.
:- impl_defined('$stream_props'/4).
:- impl_defined('$stream_set_props'/4).
:- impl_defined('$stream_add_alias'/2).
:- impl_defined('$stream_next_alias'/3).
:- impl_defined('$stream_std_alias'/2).
:- endif.

:- export(stream_is_repositionable/1).
:- doc(stream_is_repositionable(Stream), "@var{Stream} can be
   repositioned (it is not a terminal and its file can be seeked).").
:- trust pred stream_is_repositionable(+stream) + native.
:- if(defined(optim_comp)).
:- '$props'(stream_is_repositionable/1, [impnat=cbool(stream_is_repositionable)]).
:- else.
:- impl_defined(stream_is_repositionable/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(flush_output/1).
:- doc(flush_output(Stream), "Flush any buffered data to output
   stream @var{Stream}.  Output to a regular file opened by the
   program may stay buffered until @pred{flush_output/1},
   @pred{close/1} or the end of the process.").

:- trust pred flush_output(+stream) => stream + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(flush_output/1, [impnat=cinsnp(flush_output1)]).
:- else.
:- impl_defined(flush_output/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(flush_output/0).
:- doc(flush_output, "Behaves like @tt{current_output(S),
   flush_output(S)}").

:- trust pred flush_output + iso.
:- if(defined(optim_comp)).
:- '$props'(flush_output/0, [impnat=cinsnp(flush_output)]).
:- else.
:- impl_defined(flush_output/0).
:- endif.

% ---------------------------------------------------------------------------
:- export(clearerr/1).
:- doc(clearerr(Stream), "Clear the end-of-file and error indicators
   for input stream @var{Stream}.").

:- trust pred clearerr(+stream) => stream.
:- if(defined(optim_comp)).
:- '$props'(clearerr/1, [impnat=cbool(prolog_clearerr)]).
:- else.
:- impl_defined(clearerr/1).
:- endif.

% ---------------------------------------------------------------------------
:- export(current_stream/3).
:- doc(current_stream(Filename,Mode,Stream), "@var{Stream} is a
   stream which was opened in mode @var{Mode} and which is connected to
   the absolute file name @var{Filename} (an atom), to the file
   descriptor @var{Filename} (an integer, for a stream with no file
   name, such as a pipe), or to nothing (@var{Filename} is @tt{[]}, a
   memory stream).  This predicate can be used for enumerating all
   currently open streams through backtracking, except
   @tt{user_input}, @tt{user_output} and @tt{user_error}.").

:- trust pred current_stream(?atm_or_int,?io_mode,?stream) + native.
:- if(defined(optim_comp)).
:- '$props'(current_stream/3, [impnat=cbool(current_stream)]).
:- else.
:- impl_defined(current_stream/3).
:- endif.

% ---------------------------------------------------------------------------
:- export(atm_or_int/1).
:- prop atm_or_int/1 + regtype.

atm_or_int(X) :- atm(X).
atm_or_int(X) :- int(X).

% ---------------------------------------------------------------------------
:- export(stream_code/2).
:- doc(stream_code(Stream,StreamCode), "@var{StreamCode} is the file
   descriptor (an integer) corresponding to the Prolog stream
   @var{Stream}.").

:- trust pred stream_code(+stream,?int).
:- trust pred stream_code(-stream,+int).
:- if(defined(optim_comp)).
:- '$props'(stream_code/2, [impnat=cbool(prolog_stream_code)]).
:- else.
:- impl_defined(stream_code/2).
:- endif.

% ---------------------------------------------------------------------------
:- doc(file_search_path(Alias, Path), "The @concept{path alias}
   @var{Alias} is linked to path @var{Path}.  Both arguments must be
   atoms.  New facts (or clauses) of this predicate can be asserted to
   define new path aliases.  Predefined path aliases in Ciao are:

@begin{description}

@item{@tt{library}} Initially points to all Ciao library paths.  See
   @pred{library_directory/1}.

@item{@tt{engine}} The path of the @concept{Ciao engine builtins}.

@item{@tt{.}} The current path (@tt{'.'}).

@end{description}
").

:- trust success file_search_path(X,Y) => (gnd(X), gnd(Y)).
:- multifile file_search_path/2.
:- dynamic(file_search_path/2).

:- doc(library_directory(Path), "@var{Path} is a library path (a path
   represented by the @concept{path alias} @tt{library}). More library
   paths can be defined by asserting new facts (or clauses) of this
   predicate.").

:- trust success library_directory(X) => gnd(X).
:- multifile library_directory/1.
:- dynamic(library_directory/1).

% ---------------------------------------------------------------------------
:- export(absolute_file_name/2).
% TODO: Default behavior of this predicate may not be standard, fix
%   (see fixed_absolute_file_name/3)
:- doc(absolute_file_name(RelFileSpec, AbsFileSpec), "If
   @var{RelFileSpec} is an absolute pathname then do an absolute
   lookup. If @var{RelFileSpec} is a relative pathname then prefix the
   name with the name of the current directory and do an absolute
   lookup.  If @var{RelFileSpec} is a path alias, perform the lookup
   following the path alias rules (see @prop{sourcename/1}). In all
   cases: if a matching file with suffix @tt{.pl} exists, then
   @var{AbsFileSpec} will be unified with this file.  Failure to open
   a file normally causes an exception.  The behaviour can be
   controlled by the @flag{fileerrors} @concept{prolog flag}.").

:- pred absolute_file_name(+RelFileSpec, -AbsFileSpec) 
   :: sourcename * atm + native
   # "@var{AbsFileSpec} is the absolute name (with full path) of 
      @var{RelFileSpec}.".

absolute_file_name(File, Abs) :-
    absolute_file_name(File, '_opt', '.pl', '.', Abs, _, _).

% ---------------------------------------------------------------------------
:- export(absolute_file_name/3).
:- doc(absolute_file_name(Spec, AbsFile, Options), "@var{AbsFile} is
   the absolute name of @var{Spec}, a relative or absolute path or a
   @concept{path alias} (see @prop{sourcename/1}).  An alias is looked
   up in its directories, in order.  @var{Options} is a list of:

   @begin{itemize}
   @item @tt{file_type(source)}: look for the source of a module:
     @tt{Spec+Opt+Suffix} (if newer than @tt{Spec+Suffix}),
     @tt{Spec+Suffix}, @tt{Spec} (if not a directory) and, if
     @tt{Spec} is a directory, @tt{Spec/Name+Opt+Suffix} and
     @tt{Spec/Name+Suffix}, where @tt{Name} is the last name of
     @tt{Spec} (a module in its own directory).
   @item @tt{opt(Opt)}, @tt{suffix(Suffix)}: with
     @tt{file_type(source)} only, @tt{Opt} and @tt{Suffix} of the
     search (by default, @tt{'_opt'} and @tt{'.pl'}).
   @item @tt{file_type(directory)}: @var{AbsFile} is an existing
     directory.
   @item @tt{access(Mode)}: @var{AbsFile} exists and is accessible
     with @tt{Mode}: @tt{none} (the default: nothing is checked),
     @tt{exist}, @tt{read}, @tt{write}, @tt{append} (as @tt{write}),
     @tt{execute} or @tt{search} (as @tt{execute}).
   @item @tt{file_errors(Mode)}: if no file passes the checks, an
     existence error (@tt{error}) or failure (@tt{fail}); by default,
     as the @flag{fileerrors} flag says.
   @item @tt{relative_to(Dir)}: a relative @var{Spec} (and a relative
     directory of an alias) is relative to the directory @tt{Dir}
     instead of the current directory.
   @end{itemize}

   The checks (@tt{file_type(directory)} and @tt{access(Mode)} other
   than @tt{none}) skip a candidate that does not pass them, and a
   directory unless @tt{file_type(directory)} is given.  Without
   checks, @var{AbsFile} is the first candidate found or, if none
   exists, the first candidate (in the first directory of an alias).
   An unknown option is a domain error.").

:- pred absolute_file_name(+sourcename, -atm, +list) + native.

absolute_file_name(Spec, AbsFile, Options) :-
    '$absolute_file_name_opts'(Spec, Options, AbsFile).

% ---------------------------------------------------------------------------
:- export(absolute_file_name/7).
:- doc(absolute_file_name(Spec, Opt, Suffix, CurrDir, AbsFile, AbsBase, AbsDir),
   "@var{AbsFile} is the absolute name (with full path) of @var{Spec},
   which has an optional first suffix @var{Opt} and an optional second
   suffix @var{Suffix}, when the current directory is @var{CurrDir}.
   @var{AbsBase} is the same as @var{AbsFile}, but without the second
   suffix, and @var{AbsDir} is the absolute path of the directory where
   @var{AbsFile} is.  The Ciao compiler invokes this predicate with
   @var{Opt}=@tt{'_opt'} and @var{Suffix}=@tt{'.pl'} when searching
   source files.").

:- pred absolute_file_name(+sourcename,+atm,+atm,+atm,-atm,-atm,-atm)
    + native.

% Error catching for three arguments predicates of absolute_file_name/7
abs_file_name_check_atom(Arg, Number):-
    ( atom(Arg) -> 
        true 
    ; throw(error(type_error(atom, Arg), absolute_file_name/7-Number))
    ).

absolute_file_name(Spec, Opt, Suffix, CurrDir, AbsFile, AbsBase, AbsDir) :-
    abs_file_name_check_atom(Opt, 2),
    abs_file_name_check_atom(Suffix, 3),
    abs_file_name_check_atom(CurrDir, 4),
    '$absolute_file_name_checked'(Spec, Opt, Suffix, CurrDir, AbsFile, AbsBase, AbsDir).

% ---------------------------------------------------------------------------
:- export(fixed_absolute_file_name/3).
% TODO: There is a problem with absolute_file_name/?, reported by
% Paulo Moura (it duplicates the last name -- this is necessary for
% locating modules but really strange for the end user).
fixed_absolute_file_name(X, CurrDir, Y) :-
    Dummy = '/(((...D-U-M-M-Y...)))',
    atom_concat(X, Dummy, X1),
    absolute_file_name(X1, '_opt', '.pl', CurrDir, Y1, _, _),
    atom_concat(Y, Dummy, Y1).

% ---------------------------------------------------------------------------
:- export(stream/1).
:- doc(stream/1, "Streams correspond to the file pointers used at
   the operating system level, and usually represent opened files.
   There are four special streams which correspond with the operating
   system standard streams:
@begin{description}

@item{@tt{user_input}} The standard input stream, i.e. the terminal, usually.

@item{@tt{user_output}} The standard output stream, i.e. the terminal, usually.

@item{@tt{user_error}} The standard error stream.

@item{@tt{user}} The standard input or output stream, depending on context.

@end{description}

").
:- prop stream(S) + regtype # "@var{S} is an open stream.".

%  This does not capture the "not closed" fact
stream(S):- stream_alias(S).
stream(user).    %% 'user' is special: its mode depends on context!
stream('$stream'(X,Y)) :- 
    int(X), int(Y).

% ---------------------------------------------------------------------------
:- export(stream_alias/1).
:- prop stream_alias(S) + regtype # "@var{S} is the alias of an open
   stream, i.e., an atom which represents a stream at Prolog level.".

%  This does not capture the "not closed" fact
stream_alias(user_input).
stream_alias(user_output).
stream_alias(user_error).

% ---------------------------------------------------------------------------
% TODO: We need to distinguish sourcename from plain pathnames. Most
%   of those expansions are applied to all pathnames in system.c

:- export(sourcename/1).
:- doc(sourcename/1, "A source name is a flexible way of referring
   to a concrete file. A source name is either a relative or absolute
   filename given as:

@begin{itemize}

@item an atom, or

@item a unary functor (which represents a @index{path alias}, see
      below) applied to a @em{relative} path, the latter being given
      as an atom.

@end{itemize}

In all cases certain filename extensions (e.g., @tt{.pl}) can be
implicit.  In the first form above, file names can be relative to the
current directory.  Also, file names beginning with @tt{~} or @tt{$}
are treated specially.  For example,

@begin{description}

@item{@tt{'~/ciao/sample.pl'}}
is equivalent to @tt{'/home/staff/herme/ciao/sample.pl'}, if
@tt{/home/staff/herme} is the user's home directory.  (On POSIX
systems, this is equivalent to @tt{'$HOME/ciao/sample.pl'} as
explained below.)

@item{@tt{'~bardo/prolog/sample.pl'}}
is equivalent to @tt{'/home/bardo/prolog/sample.pl'}, if
@tt{/home/bardo} is @tt{bardo}'s home directory.

@item{@tt{'$UTIL/sample.pl'}}
is equivalent to @tt{'/usr/local/src/utilities/sample.pl'}, if
@tt{/usr/local/src/utilities} is the value of the environment variable
@tt{UTIL}.

@end{description}

   The second form allows using path aliases. Such aliases allow
   refering to files not with absolute file system paths but with
   paths which are relative to predefined (or user-defined) abstract
   names.  For example, given the path alias @tt{myutils} which has
   been defined to refer to path @tt{'/home/bardo/utilities'}, if that
   directory contains the file @tt{stuff.pl} then the term
   @tt{myutils(stuff)} in a @decl{use_module/1} declaration would
   refer to the file @tt{'/home/bardo/utilities/stuff.pl'} (the
   @tt{.pl} extension is implicit in the @decl{use_module/1}
   declaration).  As a special case, if that directory contains a
   subdirectory named @tt{stuff} which in turn contains the file
   @tt{stuff.pl}, the same term would refer to the file
   @tt{'/home/bardo/utilities/stuff/stuff.pl'}.  If a path alias is
   related to several paths, all paths are scanned in sequence until a
   match is found.  For information on predefined path aliases or how
   to define new path aliases, see @pred{file_search_path/2}.  ").

:- prop sourcename(F) + regtype # "@var{F} is a source name.".

sourcename(S) :- atm(S).
sourcename(S) :- struct(S).

% ---------------------------------------------------------------------------
:- export(open_option_list/1).
:- doc(open_option_list/1, "A list of options for @pred{open/4},
   currently the meaningful options are:

   @begin{description}

   @item{@tt{type(Type)}} @tt{text} or @tt{binary}: the stream is a
     text stream (only character input/output, e.g.,
     @pred{get_code/2}) or a binary one (only byte input/output, e.g.,
     @pred{get_byte/2}); the other kind is a permission error.  With no
     type option, the stream is a text stream (@tt{type(text)}).

   @item{@tt{bytes(Bool)}} With @tt{true}, a text stream also allows
     byte input/output (on the same bytes: characters are read and
     written in UTF-8), e.g., for formats that mix text and bytes;
     with @tt{false} (the default), it does not.  @tt{bytes(false)}
     with @tt{type(binary)} is a domain error.

   @item{@tt{encoding(Encoding)}} The encoding of the characters of a
     text stream: only @tt{utf8}, which every text stream has (as
     proposed in PIP 0112); any other encoding is a domain error.

   @item{@tt{alias(Alias)}} The atom @var{Alias} names the stream until
     it is closed, wherever a stream is expected.  An alias names at
     most one stream; a stream may have several.

   @item{@tt{eof_action(Action)}} What reading past the end of the
     stream does: @tt{error} (the default), @tt{eof_code} or @tt{reset}.

   @item{@tt{reposition(Bool)}} With @tt{true}, the stream must be
     repositionable (see @pred{set_stream_position/2}), else it is not
     opened; with @tt{false}, it is not.  Without the option, the stream
     is repositionable if its file can be.

   @item{@tt{lock}} Try to set an advisory lock for the file.  If the
     open mode is @tt{read}, the lock is a read (shared) lock, else it
     is a write (exclusive) lock.  If the lock cannot be acquired, the
     call waits until it is released (but can fail in exceptional cases).

   @item{@tt{lock_nb}} Same as @tt{lock}, but the call immediately fails
     if the lock cannot be acquired.

   @item{@tt{lock(Lock_Mode)}} Same as @tt{lock}, but specifying in
     @tt{Lock_Mode} whether the lock is @tt{read} (also @tt{shared}) or
     @tt{write} (also @tt{exclusive}).  This option has be included for
     compatibility with the SWI-Prolog locking options, because in
     general the type of lock should match the open mode as in the
     @tt{lock} option.

   @item{@tt{lock_nb(Lock_Mode)}} Same as the previous option but with the 
     @tt{lock_nb} behavior.

   @end{description}

   All file locking is implemented via the POSIX function fcntl().
   Please refer to its manual page for details.").

:- prop open_option_list(L) + regtype
   # "@var{L} is a list of options for @pred{open/4}.".

open_option_list(L) :- list(open_option, L).

:- prop open_option(O) + regtype
    # "@var{O} is an option for @pred{open/4}.".

open_option(type(Type)) :- stream_type(Type).
open_option(bytes(Bool)) :- bool(Bool).
open_option(encoding(utf8)).
open_option(alias(Alias)) :- atm(Alias).
open_option(eof_action(Action)) :- eof_action(Action).
open_option(reposition(Bool)) :- bool(Bool).
open_option(lock).
open_option(lock_nb).
open_option(lock(Lock_Mode)) :- lock_mode(Lock_Mode).
open_option(lock_nb(Lock_Mode)) :- lock_mode(Lock_Mode).

:- prop stream_type(T) + regtype.
stream_type(text).
stream_type(binary).

:- prop stream_eos_state(E) + regtype.
stream_eos_state(not).
stream_eos_state(at).
stream_eos_state(past).

:- prop eof_action(A) + regtype.
eof_action(error).
eof_action(eof_code).
eof_action(reset).

:- prop bool(B) + regtype.
bool(true).
bool(false).

:- prop lock_mode(M) + regtype.
lock_mode(read).
lock_mode(shared).
lock_mode(write).
lock_mode(exclusive).

% ---------------------------------------------------------------------------
:- export(pipe/2).
:- trust pred pipe(-stream, -stream) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(pipe/2, [impnat=cbool(prolog_pipe)]).
:- else.
:- impl_defined([pipe/2]).
:- endif.
