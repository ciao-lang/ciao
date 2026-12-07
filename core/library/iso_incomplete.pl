:- module(iso_incomplete, [], [assertions,isomodes,datafacts,hiord]).

:- doc(title, "ISO Prolog compatibility layer").

:- doc(author, "The Ciao Development Team").

:- doc(module, "This module provides some additional ISO Prolog
   predicates whose implementation is not yet complete.").

:- doc(bug, "Introduce iso_incomplete/1 property? Or wait until we can merge them?"). 

:- doc(bug, "char_conversion(_,_) :- not_yet_implemented.").
:- doc(bug, "current_char_conversion(_,_) :- not_yet_implemented.").

:- use_module(engine(io_basic)).
:- use_module(engine(stream_basic)).
:- use_module(library(io_alias_redirection), [get_stream/2]).
:- use_module(library(iso_char)).
:- use_module(library(read)).
:- use_module(library(write)).
:- use_module(library(operators)).
:- use_module(library(lists), [length/2, append/3]).
:- use_module(engine(internals), [
    '$predicate_property'/3, '$current_clauses'/2,
    '$current_instance'/5, '$unlock_predicate'/1,
    term_to_meta/2, '$compile_term'/2,
    '$inserta'/2, '$insertz'/2, '$erase'/1, '$abolish'/1]).
:- use_module(engine(runtime_control), [module_split/3, current_prolog_flag/2]).
:- use_module(engine(basic_props), [callable/1]).
:- use_module(library(dynamic/dynamic_rt), [wellformed_body/3]).
:- import(dynamic_rt, [dynamic1/2]). % (low-level import; not exported)

% ---------------------------------------------------------------------------

:- export(absolute_file_name/2).
absolute_file_name(Path, ExpandedPath) :-
    fixed_absolute_file_name(Path, '.', ExpandedPath).

% ---------------------------------------------------------------------------
% (Extended stream properties)

% Stream aliases (one stream per alias)
:- data '$alias_stream'/2.
% Inverse index (from stream to aliases)
:- data '$stream_alias'/2.

:- data '$stream_type'/2. % Stream type
:- data '$stream_eof_action'/2. % Stream eof_action
:- data '$stream_reposition'/2. % Stream reposition

set_aliases([], _).
set_aliases([Alias|Aliases], Stream) :-
    set_alias(Alias, Stream),
    set_aliases(Aliases, Stream).

set_alias(Alias, Stream) :-
    % Remove alias 
    ( retract_fact('$alias_stream'(Alias,S)),
      retract_fact('$stream_alias'(S,Alias)),
        fail
    ; true
    ),
    % Assert (two indices)
    asserta_fact('$alias_stream'(Alias, Stream)),
    asserta_fact('$stream_alias'(Stream, Alias)).

% Remove aliases associated to Stream
remove_aliases(Stream) :-
    ( retract_fact('$stream_alias'(Stream, Alias)),
      retract_fact('$alias_stream'(Alias, _)),
        fail
    ; true
    ).

% alias_stream(?Alias,?Stream): Stream is the stream associated to Alias
alias_stream(Alias, Stream) :- nonvar(Alias), !,
    '$alias_stream'(Alias, Stream).
alias_stream(Alias, Stream) :- % (nondet)
    '$stream_alias'(Stream, Alias).

set_stream_type(Stream, Type) :-
    ( Type = text -> true ; set_fact('$stream_type'(Stream, Type)) ).

get_stream_type(Stream, Type) :-
    ( '$stream_type'(Stream, Type0) -> true ; Type0 = text ),
    Type = Type0.

get_stream_eof_action(Stream, Action) :-
    ( '$stream_eof_action'(Stream, Action0) -> true ; Action0 = eof_code ),
    Action = Action0.

set_eof_action(Stream,EofAction) :-
    set_fact('$stream_eof_action'(Stream, EofAction)) .

set_reposition(Stream, Reposition) :-
    set_fact('$stream_reposition'(Stream, Reposition)).

remove_stream_data(S) :-
    remove_aliases(S),
    retractall_fact('$stream_type'(S,_)),
    retractall_fact('$stream_eof_action'(S,_)),
    retractall_fact('$stream_reposition'(S,_)).

% ---------------------------------------------------------------------------

:- export(open/3).
:- pred open(+sourcename, +io_mode, ?stream).

open(File, Mode, Stream) :-
    chk_domain_nonvar(io_mode, Mode, open/3),
    stream_basic:open(File, Mode, Stream).

% ---------------------------------------------------------------------------
% TODO: argument order changed!

:- export(open/4).
:- pred open(+sourcename, +io_mode, ?stream, +open_option_list).

open(File, Mode, Stream, Opts) :-
    chk_nonvar(File, open/4),
    chk_domain_nonvar(io_mode, Mode, open/4),
    get_open_opts(Opts, OtherOpts, text, Type, Aliases, error, EofAction, default, ReqReposition),
    stream_basic:open(File, Mode, Stream, OtherOpts),
    set_stream_type(Stream, Type),
    set_aliases(Aliases, Stream),
    set_eof_action(Stream, EofAction),
    set_open_reposition(Stream, ReqReposition).

% Record the repositionability of the just-opened Stream. An explicit
% reposition(false) makes the stream non-repositionable; reposition(true)
% requires a repositionable device (otherwise close it and raise a
% permission error, ISO 7.10.2.11); an unspecified option follows the
% device capability.
set_open_reposition(Stream, ReqReposition) :-
    ( stream_is_repositionable(Stream) -> DeviceRepos = true ; DeviceRepos = false ),
    ( ReqReposition == true, DeviceRepos == false ->
        remove_stream_data(Stream),
        stream_basic:close(Stream),
        throw(error(permission_error(open, source_sink, reposition(true)), open/4))
    ; ReqReposition == false ->
        Repos = false   % explicit reposition(false): not repositionable
    ; Repos = DeviceRepos % reposition(true) on a capable device, or unspecified
    ),
    set_reposition(Stream, Repos).

% TODO:[JF] what should we do with repeated options?

% Get (and check) open options
get_open_opts(Opts, _, _, _, _, _, _, _, _) :- var(Opts), !, throw(error(instantiation_error, open/4)).
get_open_opts([], [], Type, Type, [], EofAction, EofAction, Reposition, Reposition) :- !.
get_open_opts(Opts0, OtherOpts, Type0, Type, Aliases, EofAction0, EofAction, Reposition0, Reposition) :-
    ( Opts0 = [Opt|Opts] -> true
    ; throw(error(type_error(list, Opts0), open/4))
    ),
    chk_nonvar(Opt, open/4),
    ( Opt = alias(Alias) ->
        check_alias(Alias),
        OtherOpts = OtherOpts0,
        Type1 = Type0,
        Aliases = [Alias|Aliases0],
        EofAction1 = EofAction0,
        Reposition1 = Reposition0
    ; Opt = type(Type1), nonvar(Type1), stream_type_t(Type1) ->
        OtherOpts = OtherOpts0,
        Aliases = Aliases0,
        EofAction1 = EofAction0,
        Reposition1 = Reposition0
    ; Opt = eof_action(EofAction1), nonvar(EofAction1), eof_action_t(EofAction1) ->
        OtherOpts = OtherOpts0,
        Type1 = Type0,
        Aliases = Aliases0,
        Reposition1 = Reposition0
    ; Opt = reposition(Reposition1) ->
        OtherOpts = OtherOpts0,
        Type1 = Type0,
        Aliases = Aliases0,
        EofAction1 = EofAction0
    ; ( open_option(Opt) -> true % other Ciao options % TODO: fix
      ; throw(error(domain_error(stream_option, Opt), open/4))
      ),
      OtherOpts = [Opt|OtherOpts0],
      Type1 = Type0,
      Aliases = Aliases0,
      EofAction1 = EofAction0,
      Reposition1 = Reposition0
    ),
    get_open_opts(Opts, OtherOpts0, Type1, Type, Aliases0, EofAction1, EofAction, Reposition1, Reposition).

:- import(stream_basic, [open_option/1]).

% Alias must be an atom and it cannot be reused
check_alias(Alias) :-
    chk_domain(atom, Alias, 'stream_basic:$open'/4-4),
    ( '$alias_stream'(Alias, _) ->
        % reusing alias not allowed
        throw(error(permission_error(open, source_sink, alias(Alias)), 'stream_basic:$open'/4-4))
    ; true
    ).

stream_type_t(binary).
stream_type_t(text).

eof_action_t(eof_code).
eof_action_t(reset).
eof_action_t(error).

% ---------------------------------------------------------------------------

:- prop stream_or_alias/1 + regtype.
stream_or_alias(X) :- atom(X). % TODO: complete
stream_or_alias(X) :- stream(X). % TODO: complete

:- export(close/1).
:- pred close(@stream_or_alias). 
close(S) :-
    chk_nonvar(S, close/1),
    iso_incomplete:close(S, []).

:- redefining(close/2).
:- export(close/2).
:- pred close(@stream_or_alias,@close_options). 
close(S, Opts) :-
    get_close_opts(Opts, false, Force),
    chk_resolve_stream_alias(S, S2, close/2),
    remove_stream_data(S2),
    ( Force == true ->
        % force(true): an error raised while closing is ignored, the
        % stream is closed anyway (ISO 8.11.6.1)
        catch(stream_basic:close(S2), _, true)
    ; stream_basic:close(S2)
    ).
    
:- export(close_options/1).
:- prop close_options(L) + regtype
   # "@var{L} is a list of @prop{close_option/1}.".

close_options([]).
close_options([O|Os]):-
    close_option(O),
    close_options(Os).

:- redefining(close_option/1).
:- export(close_option/1).
:- prop close_option(O) + regtype 
   # "@var{O} is an option for close/2: @includedef{close_option/1}.".

close_option(force(true)).
close_option(force(false)).

% Get (and check) close options
get_close_opts(Opts, _, _) :- var(Opts), !, throw(error(instantiation_error, close/2)).
get_close_opts([], Force0, Force) :- !, Force=Force0.
get_close_opts(Opts0, _Force0, Force) :-
    ( Opts0 = [Opt|Opts] -> true
    ; throw(error(type_error(list, Opts0), close/2))
    ),
    chk_nonvar(Opt, open/4),
    ( Opt = force(Force1), atom(Force1), ( Force1 = true ; Force1 = false ) ->
        true
    ; throw(error(domain_error(close_option, Opt), close/2))
    ),
    get_close_opts(Opts, Force1, Force).

% ---------------------------------------------------------------------------

:- redefining(stream_property/2).
:- export(stream_property/2).
:- pred stream_property(?stream, ?stream_property).

:- doc(bug, "stream_property/2 not complete w.r.t. iso standard.").

stream_property(S, P) :- 
    nonvar(S),
    ( S=user_output,S1=S
    ; S=user_input,S1=S
    ; S=user_error,S1=S
    ; get_stream(user_output, S),S1=user_output
    ; get_stream(user_input, S),S1=user_input
    ; get_stream(user_error, S),S1=user_error
    ), !,
    usr_stream_property(S1, P).
stream_property(S, P) :- 
    var(S),
    ( get_stream(user_output, S)
    ; get_stream(user_input, S)
    ; get_stream(user_error, S)
    ),
    stream_property(S, P).
stream_property(S, P) :-
    chk_domain_if_nonvar(stream, S, stream_property/2),
    chk_domain_if_nonvar(stream_property, P, stream_property/2),
    current_stream(File, Mode, S), % TODO: segfault with get_stream(user_output, S), current_stream(A,B,S).
    ( P = file_name(File), is_file_name(File)
    ; P = mode(Mode)
    ; P = alias(Alias), alias_stream(Alias, S)
    ; P = type(Type), get_stream_type(S, Type)
    ; P = end_of_stream(EOS), stream_state(S, EOS)
    ; P = input, Mode = read
    ; P = output, \+ Mode = read
    ; P = reposition(R), stream_reposition_prop(S, R)
    ; P = position(Pos), stream_position_prop(S, Pos)
    ).

% (current_stream/3 gives a descriptor (an integer) for a pipe and []
% for a memory stream)
is_file_name(File) :- atom(File), File \== [].

stream_reposition_prop(S, R) :-
    ( '$stream_reposition'(S, true) -> R = true ; R = false ).

% The position property is reported whenever the stream tracks a position,
% independently of whether the stream can be repositioned.
stream_position_prop(S, '$stream_position'(CharNo, LineNo, LinePos, ByteNo)) :-
    character_count(S, CharNo),
    line_count(S, LineNo),
    line_position(S, LinePos),
    stream_byte_position(S, ByteNo).

% TODO: special cases, fix
usr_stream_property(user_output, P) :- 
    % TODO: fix get_stream/2 segfault, make this unnecessary
    ( P = output
    ; P = alias(user_output)
    ; P = eof_action(reset)
    ; P = mode(append)
    ; P = type(text)
    ; P = reposition(false)
    ).
usr_stream_property(user_input, P) :- 
    ( P = input
    ; P = alias(user_input)
    ; P = eof_action(reset)
    ; P = mode(read)
    ; P = type(text)
    ; P = reposition(false)
    ).
usr_stream_property(user_error, P) :- 
    ( P = error
    ; P = alias(user_error)
    ; P = eof_action(reset)
    ; P = mode(append)
    ; P = type(text)
    ; P = reposition(false)
    ).

% TODO: check (JF)
stream_state(Stream, EOS) :-
    % TODO: if it is an output stream EOS = not    
    ( io_basic:at_end_of_stream(Stream) ->
      catch(io_basic:peek_code(Stream, Code),
            error(permission_error(access, past_end_of_stream, _), _),
            true), 
      ( Code == -1 ->
          EOS = at  
      ; EOS = past  
      )
    ; EOS = not
    ).

:- export(stream_property/1).
:- prop stream_property(P) + regtype
   # "@var{P} is a valid stream property: @includedef{stream_property/1}".  

stream_property(input).
stream_property(output).
stream_property(file_name(File)) :- atm(File).
stream_property(mode(Mode)) :- atm(Mode).
stream_property(type(Type)) :- atm(Type).
stream_property(alias(Alias)) :- atm(Alias).
stream_property(end_of_stream(EOS)) :- end_of_stream_t(EOS).

is_stream_property(input).
is_stream_property(output).
is_stream_property(file_name(_)).
is_stream_property(mode(_)).
is_stream_property(type(_)).
is_stream_property(alias(_)).
is_stream_property(end_of_stream(_)).
is_stream_property(position(_)).
is_stream_property(reposition(_)).

:- prop end_of_stream_t(Type) + regtype
   # "@var{Type} depends on the current position of the stream in the file:
      @begin{itemize}
      @item @tt{not}: not all the characters have been read
      @item @tt{at}: located just before the @tt{end_of_file} and
      @item @tt{past}: all the characters have already been read and @tt{end_of_file}
      @end{itemize}".

end_of_stream_t(at).
end_of_stream_t(past).
end_of_stream_t(not).

%----------------------------------------------------------------------------

% TODO: implement. This only covers some exception handling.
%
%   use a '$pos' term and encode all relevant info (see stream_basic.c)
%     last_nl_pos
%     nl_count
%     rune_count
%     and use fseek

:- redefining(set_stream_position/2).
:- export(set_stream_position/2).
set_stream_position(Stream, Pos) :-
    chk_resolve_stream_alias(Stream, S2, set_stream_position/2),
    chk_domain_nonvar(stream_position, Pos, set_stream_position/2),
    ( stream_is_open(S2) -> true
    ; throw(error(existence_error(stream, Stream), set_stream_position/2))
    ),
    ( '$stream_reposition'(S2, true) -> true
    ; throw(error(permission_error(reposition, stream, Stream), set_stream_position/2))
    ),
    Pos = '$stream_position'(CharNo, LineNo, LinePos, ByteNo),
    ( stream_set_position(S2, CharNo, LineNo, LinePos, ByteNo) -> true
    ; throw(error(permission_error(reposition, stream, Stream), set_stream_position/2))
    ).

:- export(set_input/1). 
set_input(S) :-
    chk_resolve_stream_alias(S, S2, set_input/1),
    fix_err(stream_basic:set_input(S2), set_input_err).

set_input_err(permission_error(access, stream, S), permission_error(input, stream, S)).

:- export(set_output/1).
set_output(S) :-
    chk_resolve_stream_alias(S, S2, set_output/1),
    fix_err(stream_basic:set_output(S2), set_output_err).

set_output_err(permission_error(modify, stream, S), permission_error(output, stream, S)).

:- export(flush_output/1).
flush_output(S) :-
    chk_resolve_stream_alias(S, S2, flush_output/1),
    fix_err(stream_basic:flush_output(S2), flush_output_err).

flush_output_err(permission_error(modify, stream, S), permission_error(output, stream, S)).
% TODO: check, must be raised when stream is an input stream (JF)
flush_output_err(domain_error(stream_or_alias, S), permission_error(output, stream, S)).

:- export(current_input/1).
% Note: a closed handle is still a stream-term, so it passes the domain
% check and the query fails on unification (it is not the current stream).
current_input(S) :-
    chk_domain_if_nonvar(stream, S, current_input/1),
    stream_basic:current_input(S0),
    ensure_no_alias(S0, S1), % TODO: it should return a stream, not an alias
    unif_stream(S, S1).

stream_is_open(S) :- stream_alias(S), !. % user_input/output/error
stream_is_open(user) :- !.
stream_is_open(S) :- current_stream(_, _, S), !.

% TODO:[JF] resolve S if output, so that we accept stream_alias on results
unif_stream(S, S1) :-
    ( atom(S), get_stream(S, Sa) -> Sa=S1
    ; S=S1
    ).

:- export(current_output/1).
current_output(S) :-
    chk_domain_if_nonvar(stream, S, current_output/1),
    stream_basic:current_output(S0),
    ensure_no_alias(S0, S1), % TODO: it should return a stream, not an alias
    unif_stream(S, S1).

ensure_no_alias(S0, S) :-
    ( atom(S0) -> get_stream(S0, S) ; S = S0 ).

:- export(at_end_of_stream/1).
at_end_of_stream(S) :-
    chk_resolve_stream_alias(S, S2, at_end_of_stream/1),
    io_basic:at_end_of_stream(S2).

:- export(get_code/1).
get_code(A) :-
    chk_domain_if_nonvar(in_character_code, A, get_code/1),
    iso_incomplete:current_input(S),
    iso_incomplete:get_code(S, A).

:- export(get_code/2).
get_code(S,A) :-
    chk_domain_if_nonvar(in_character_code, A, get_code/2),
    chk_resolve_stream_alias_type(input, S, S2, text, get_code/2),
    fix_eof(S2, -1, io_basic:get_code, A),
    postchk_character_code(A, get_code/2).
 
:- export(peek_code/1).
peek_code(A) :-
    chk_domain_if_nonvar(in_character_code, A, peek_code/1),
    iso_incomplete:current_input(S),
    iso_incomplete:peek_code(S, A).

:- export(peek_code/2). 
peek_code(S,A) :-
    chk_domain_if_nonvar(in_character_code, A, peek_code/2),
    chk_resolve_stream_alias_type(input, S, S2, text, peek_code/2),
    fix_eof(S2, -1, io_basic:peek_code, A),
    postchk_character_code(A, peek_code/2).

:- export(put_code/2). 
put_code(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, put_code/2),
    fix_err(io_basic:put_code(S2,A), out_err_fix).

% TODO: permission_error(modify, stream, S) is valid for set_stream_type/2, set_stream_eof_action/2
out_err_fix(permission_error(modify, stream, S), permission_error(output, stream, S)).

:- export(nl/1). 
nl(S) :-
    chk_resolve_stream_alias_type(output, S, S2, text, nl/1),
    fix_err(io_basic:nl(S2), out_err_fix).

:- export(tab/2).
tab(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, tab/2),
    io_basic:tab(S2,A).

:- export(get_byte/1).
get_byte(A) :-
    chk_domain_if_nonvar(in_byte, A, get_byte/1),
    iso_incomplete:current_input(S),
    iso_incomplete:get_byte(S, A).

:- export(get_byte/2).
get_byte(S,A) :-
    chk_domain_if_nonvar(in_byte, A, get_byte/2),
    chk_resolve_stream_alias_type(input, S, S2, binary, get_byte/2),
    fix_eof(S2, -1, io_basic:get_byte, A).

:- export(peek_byte/1).
peek_byte(A) :-
    chk_domain_if_nonvar(in_byte, A, peek_byte/1),
    iso_incomplete:current_input(S), iso_incomplete:peek_byte(S, A).

:- export(peek_byte/2).
peek_byte(S,A) :-
    chk_domain_if_nonvar(in_byte, A, peek_byte/2),
    chk_resolve_stream_alias_type(input, S, S2, binary, peek_byte/2),
    fix_eof(S2, -1, io_basic:peek_byte, A).

:- export(put_byte/1).
put_byte(A) :-
    iso_incomplete:current_output(S),
    iso_incomplete:put_byte(S, A).

:- export(put_byte/2). 
put_byte(S,A) :-
    chk_nonvar(A, put_byte/2),
    chk_domain_if_nonvar(byte, A, put_byte/2),
    chk_resolve_stream_alias_type(output, S, S2, binary, put_byte/2),
    fix_err(io_basic:put_byte(S2,A), out_err_fix).

:- export(display/2). 
display(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, display/2),
    io_basic:display(S2,A).

:- export(displayq/2). 
displayq(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, displayq/2),
    io_basic:displayq(S2,A).

:- export(get_char/1).
get_char(A) :-
    chk_domain_if_nonvar(in_character, A, get_char/1),
    iso_incomplete:current_input(S),
    iso_incomplete:get_char(S, A).

:- export(get_char/2).
get_char(S,A) :-
    chk_domain_if_nonvar(in_character, A, get_char/2),
    chk_resolve_stream_alias_type(input, S, S2, text, get_char/2),
    fix_eof(S2, end_of_file, iso_char:get_char, A),
    postchk_character(A, get_char/2).

:- export(peek_char/1).
peek_char(A) :-
    chk_domain_if_nonvar(in_character, A, peek_char/1),
    iso_incomplete:current_input(S),
    iso_incomplete:peek_char(S, A).

:- export(peek_char/2). 
peek_char(S,A) :-
    chk_domain_if_nonvar(in_character, A, peek_char/2),
    chk_resolve_stream_alias_type(input, S, S2, text, peek_char/2),
    fix_eof(S2, end_of_file, iso_char:peek_char, A),
    postchk_character(A, peek_char/2).
    
:- export(put_char/1).
put_char(A) :-
    iso_incomplete:current_output(S),
    iso_incomplete:put_char(S, A).

:- export(put_char/2).
put_char(S,A) :-
    chk_domain_nonvar(character, A, put_char/2),
    chk_resolve_stream_alias_type(output, S, S2, text, put_char/2),
    fix_err(iso_char:put_char(S2,A), out_err_fix).

:- export(read/1).
read(A) :-
    iso_incomplete:current_input(S), iso_incomplete:read_term(S, A, []).

:- export(read/2).
read(S,A) :-
    chk_resolve_stream_alias_type(input, S, S2, text, read/2),
    read:read(S2,A).

:- export(read_term/2).
read_term(A, B) :-
    iso_incomplete:current_input(S), iso_incomplete:read_term(S, A, B).

:- export(read_term/3).
read_term(S,A,B) :-
    chk_resolve_stream_alias_type(input, S, S2, text, read_term/3),
    fix_err(read:read_term(S2,A,B), read_term_fix(S2)).

% read_term_fix(permission_error(access, past_end_of_stream, S), permission_error(input, past_end_of_stream, S1)) :- ensure_no_alias(S, S1). % TODO: rename before?
% read_term_fix(permission_error(access, stream, S), permission_error(input, stream, S1))  :- ensure_no_alias(S, S1). % TODO: rename before?
read_term_fix(ActualS, permission_error(access, past_end_of_stream, S0), permission_error(input, past_end_of_stream, S)) :- fix_nil_stream(ActualS, S0, S).
read_term_fix(_, permission_error(access, stream, S), permission_error(input, stream, S)).

% TODO: read_term/3 uses set_input internally and forgets about the actual stream, thus the error is meaningless, resolve the alias instead
fix_nil_stream(ActualS, [], S) :- !, S = ActualS.
fix_nil_stream(_, S, S).

:- export(write_term/2).
write_term(A, B) :-
    iso_incomplete:current_output(S), iso_incomplete:write_term(S, A, B).

% TODO: type_error should report the whole list, or just the tail
:- export(write_term/3).
write_term(S,A,B) :-
    chk_resolve_stream_alias_type(output, S, S2, text, write_term/3),
    write:write_term(S2,A,B).

:- export(write/1).
write(A) :-
    iso_incomplete:current_output(S), iso_incomplete:write_term(S, A, [numbervars(true)]).

:- export(write/2). 
write(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, write/2),
    fix_err(write:write(S2,A), out_err_fix).

:- export(writeq/2). 
writeq(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, writeq/2),
    write:writeq(S2,A).

:- export(write_canonical/2). 
write_canonical(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, write_canonical/2),
    write:write_canonical(S2,A).

:- export(print/2). 
print(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, print/2),
    write:print(S2,A).

:- export(printq/2). 
printq(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, printq/2),
    write:printq(S2,A).

:- export(portray_clause/2).
portray_clause(S,A) :-
    chk_resolve_stream_alias_type(output, S, S2, text, portray_clause/2),
    write:portray_clause(S2,A).

:- export(current_op/3).
current_op(S,A,B) :- 
    chk_domain_if_nonvar(atom, B, current_op/3),
    chk_domain_if_nonvar(operator_specifier, A, current_op/3),
    chk_domain_if_nonvar(operator_priority, S, current_op/3),
    operators:current_op(S,A,B).

:- export(op/3).
op(S,A,B) :-
    chk_domain_nonvar(operator_priority, S, op/3),
    chk_ops(B),
    chk_domain_nonvar(operator_specifier, A, op/3),
    operators:op(S,A,B).

chk_ops(B) :-
    ( atom(B) -> true
    ; chk_ops_list(B)
    ).

chk_ops_list(Xs) :- var(Xs), !, throw(error(instantiation_error, op/3)).
chk_ops_list([]) :- !.
chk_ops_list([X|Xs]) :- !,
    chk_nonvar(X, op/3),
    ( X = ',' -> throw(error(permission_error(modify,operator,','), op/3))
    ; ( atom(X) -> true ; throw(error(type_error(atom,X), op/3)) )
    ),
    chk_ops_list(Xs).
chk_ops_list(Xs) :- throw(error(type_error(list, Xs), op/3)).

chk_resolve_stream_alias(S, S2, Where) :-
    chk_domain_nonvar(stream_or_alias, S, Where),
    resolve_stream_alias(S, S2, Where).

resolve_stream_alias(Alias, Stream, Where) :- atom(Alias), !,
    ( Alias = user_input -> Stream = Alias
    ; Alias = user_output -> Stream = Alias
    ; Alias = user_error -> Stream = Alias
    ; Alias = user -> Stream = Alias
    ; '$alias_stream'(Alias, Stream0) -> Stream = Stream0
    ; throw(error(existence_error(stream, Alias), Where))
    ).
resolve_stream_alias(Stream, Stream, _Where).

chk_resolve_stream_alias_type(Mode, S, S2, Type, Where) :-
    chk_resolve_stream_alias(S, S2, Where),
    chk_stream_type(Mode, S2, Type, Where).

chk_stream_type(Op, Stream, Type, Culprit) :- 
    stream_property(Stream, Op), !,
    get_stream_type(Stream, Type0),
    ( Type0 = Type -> true
    ; stream_type_to_perm(Type0, Perm),
      throw(error(permission_error(Op, Perm, Stream), Culprit))
    ).  
chk_stream_type(_Op, _Stream, _Type, _Culprit). % TODO: mode mismatch, checked later

stream_type_to_perm(text, text_stream).
stream_type_to_perm(binary, binary_stream).

% TODO: very slow! this must be implemented in stream_basic.c
:- meta_predicate fix_eof(?, ?, pred(2), ?).
fix_eof(Stream, Eof, Pred, Code) :-
    get_stream_eof_action(Stream, Action),
    catch(fix_err(Pred(Stream, Code), fix_access_err), 
          error(permission_error(access, past_end_of_stream, _ErrStream), ImplDef), % TODO: fixme, Ciao should throw 'input' instead of 'access'
          handle_fix_eof(Action, Eof, Pred, Stream, ImplDef, Code)).

fix_access_err(permission_error(access, stream, S), permission_error(input, stream, S)).

:- meta_predicate handle_fix_eof(?, ?, pred(2), ?, ?, ?).    
handle_fix_eof(Action, Eof, Pred, Stream, ImplDef, Code) :-
    ( Action = eof_code -> Code = Eof
    ; Action = reset -> clearerr(Stream), Pred(Stream, Code)
    ; Action = error -> throw(error(permission_error(input, past_end_of_stream, Stream), ImplDef))
    ).

postchk_character_code(Code, Where) :-
    % NOTE: the ISO standard says that the repr error here is
    %   'character' instead of 'character_code' (JF)
    ( Code = 0 -> throw(error(representation_error(character), Where))
    ; true
    ).

postchk_character(Char, Where) :-
    ( Char = '' -> throw(error(representation_error(character), Where)) % TODO: more cases? (JF)
    ; true
    ).
  
% % TODO: unused?
% fix_exception_peek_char_type_error(Stream, Pred) :-
%     catch(Pred(Stream),
%           error(permission_error(access, past_end_of_stream, _ErrStream), ImplDef),
%           throw(error(type_error(in_character,1),ImplDef))).

% ----------------------------------------------------------------
%! # checks

chk_nonvar(X, Where) :-
    ( var(X) -> throw(error(instantiation_error, Where)) ; true ).

chk_domain_if_nonvar(Ty, X, Where) :-
    ( var(X) -> true
    ; chk_domain(Ty, X, Where)
    ).

chk_domain_nonvar(Ty, X, Where) :-
    chk_nonvar(X, Where),
    chk_domain(Ty, X, Where).

chk_domain(true, _, _) :- !. % (trivial check, for is_dom/2)
chk_domain(Ty, X, Where) :- is_dom(Ty, TyBase), !,
    chk_domain(TyBase, X, Where), % Note: first check base type
    ( \+ check_ty(Ty, X) -> throw(error(domain_error(Ty, X), Where)) ; true ).
chk_domain(Ty, X, Where) :- is_rep(Ty, TyBase), !,
    chk_domain(TyBase, X, Where), % Note: first check base type
    ( \+ check_ty(Ty, X) -> throw(error(representation_error(Ty), Where)) ; true ).
chk_domain(Ty, X, Where) :-
    ( \+ check_ty(Ty, X) -> throw(error(type_error(Ty, X), Where)) ; true ).

% types representing domains
is_dom(stream, true).
is_dom(stream_property, true).
is_dom(stream_position, true).
is_dom(operator_specifier, atom).
is_dom(operator_priority, integer).
is_dom(io_mode, atom).

% representation checks
is_rep(character_code, integer).
is_rep(in_character_code, integer).

% (instantiation checks)
check_ty(stream, X) :- nonvar(X), stream(X).
check_ty(stream_or_alias, X) :- nonvar(X), stream_or_alias(X).
check_ty(integer, X) :- integer(X).
check_ty(atom, X) :- atom(X).
check_ty(byte, X) :- is_byte(X).
check_ty(in_byte, X) :- is_in_byte(X).
check_ty(character, X) :- is_character(X).
check_ty(in_character, X) :- is_in_character(X).
check_ty(character_code, X) :- is_character_code(X).
check_ty(in_character_code, X) :- is_in_character_code(X).
check_ty(operator_specifier, X) :- nonvar(X), is_operator_specifier(X).
check_ty(operator_priority, X) :- is_operator_priority(X).
check_ty(stream_property, X) :- nonvar(X), is_stream_property(X).
check_ty(stream_position, X) :- nonvar(X), X = '$stream_position'(C,L,LP,B),
    integer(C), integer(L), integer(LP), integer(B).
check_ty(io_mode, X) :- nonvar(X), io_mode(X).

% Common types:
%
%   byte: integer in 0..255 interval
%   in_byte: integer in 0..255 interval or -1 for end-of-file
%   character: a character atom
%   in_character: a character atom or end_of_file
%   character_code: integer in 1..maxcode interval
%   in_character_code: integer in 1..maxcode interval or -1 for end-of-file

% Note: maxcode relaxed for unicode % TODO: add some value?

is_byte(Byte) :- integer(Byte), Byte >= 0, Byte =< 255.

is_in_byte(Byte) :- integer(Byte),
    ( Byte = -1 -> true
    ; Byte >= 0, Byte =< 255
    ).

is_character_code(Code) :- integer(Code), Code >= 1.

is_in_character_code(Code) :- integer(Code),
    ( Code = -1 -> true
    ; Code >= 1
    ).

is_character(Char) :-
    atom(Char),                   
    atom_length(Char, 1),         
    char_code(Char, Code),        
    Code >= 0.

is_in_character(Char) :-
    atom(Char),
    ( Char = end_of_file -> true
    ; atom_length(Char, 1),
      char_code(Char, Code),
      Code >= 0
    ).

is_operator_priority(X) :-
    integer(X),
    X >= 0,
    X =< 1200.

% TODO: It is duplicated in basic_props.pl
is_operator_specifier(X) :-
    ( X = fy ;
      X = fx ;        
      X = yfx ;
      X = xfy ;
      X = xfx ;
      X = yf ;
      X = xf ).

% Fix errors
:- meta_predicate fix_err(goal, pred(2)).
fix_err(G, ErrTr) :-
    catch(G, E, fix_err_(E, ErrTr)).

:- meta_predicate fix_err_(?, pred(2)).
fix_err_(E, ErrTr) :-
    ( E = error(E0, Where), ErrTr(E0, E1) -> throw(error(E1, Where))
    ; throw(E)
    ).

% ---------------------------------------------------------------------------
%! # UTF-8 (code-point) aware atom/char predicates
%
% The engine's atom_codes/2, atom_length/2 (and library(iso_char)'s
% char_code/2, atom_chars/2, char_codes/2, which build on them) count and
% index in BYTES. Under ISO an atom's "characters" are code points, so
% these versions reason in code points, mapping to/from the underlying
% UTF-8 byte string with string_bytes/2 (engine io_basic; the identity on
% ASCII) and the byte-based engine predicate atomic_basic:atom_codes/2.
% The char predicates are otherwise identical to the library(iso_char)
% ones; only the atom_codes/2 and atom_length/2 they rest on differ.

:- redefining(atom_codes/2).
:- redefining(atom_length/2).
:- redefining(char_code/2).
:- redefining(char_codes/2).
:- redefining(atom_chars/2).

:- export(atom_codes/2).
atom_codes(Atom, Codes) :-
    ( nonvar(Atom) ->
        atomic_basic:atom_codes(Atom, Bs),
        string_bytes(Codes, Bs)
    ; string_bytes(Codes, Bs) ->
        atomic_basic:atom_codes(Atom, Bs)
    ; % var Codes, or a malformed code list: let the engine raise the
      % corresponding ISO error (instantiation_error, type_error, ...).
      atomic_basic:atom_codes(Atom, Codes)
    ).

:- export(atom_length/2).
atom_length(Atom, Length) :-
    ( \+ atom(Atom) ->
        atomic_basic:atom_length(Atom, Length) % instantiation/type errors
    ; nonvar(Length), \+ integer(Length) ->
        throw(error(type_error(integer, Length), atom_length/2-2))
    ; integer(Length), Length < 0 ->
        throw(error(domain_error(not_less_than_zero, Length), atom_length/2-2))
    ; atomic_basic:atom_codes(Atom, Bs), string_bytes(Cps, Bs), length(Cps, Length)
    ).

:- export(char_code/2).
char_code(Char, Code) :-
    ( var(Char), var(Code) ->
        throw(error(instantiation_error, char_code/2))
    ; nonvar(Char), \+ one_char_atom(Char) ->
        throw(error(type_error(character, Char), char_code/2-1))
    ; nonvar(Code), \+ integer(Code) ->
        throw(error(type_error(integer, Code), char_code/2-2))
    ; nonvar(Code), Code < 0 ->
        throw(error(representation_error(character_code), char_code/2-2))
    ; atom_codes(Char, [Code])
    ).

one_char_atom(X) :- atom(X), atom_length(X, 1).

:- export(char_codes/2).
char_codes([], []).
char_codes([Char|Chars], [C|Cs]) :- char_code(Char, C), char_codes(Chars, Cs).

:- export(atom_chars/2).
atom_chars(Atom, Chars) :-
    ( nonvar(Atom) ->
        ( atom(Atom) -> atom_codes(Atom, S), char_codes(Chars, S)
        ; throw(error(type_error(atom, Atom), atom_chars/2-1))
        )
    ; var(Chars) -> throw(error(instantiation_error, atom_chars/2))
    ; check_chars(Chars, atom_chars/2-2),
      char_codes(Chars, S),
      atom_codes(Atom, S)
    ).

:- redefining(number_chars/2).
:- export(number_chars/2).
number_chars(Number, Chars) :-
    ( nonvar(Number) ->
        ( number(Number) -> number_codes(Number, S), char_codes(Chars, S)
        ; throw(error(type_error(number, Number), number_chars/2-1))
        )
    ; var(Chars) -> throw(error(instantiation_error, number_chars/2))
    ; check_chars(Chars, number_chars/2-2),
      char_codes(Chars, S),
      % A valid character that is not part of a number (e.g. 'á') passes
      % check_chars but makes number_codes/2 fail/raise syntax_error;
      % report it as a number_chars/2 syntax error.
      ( catch(number_codes(Number0, S), error(syntax_error(_),_), fail) ->
          Number = Number0
      ; throw(error(syntax_error(illegal_number), number_chars/2))
      )
    ).

check_chars(Chars, Loc) :- check_chars_(Chars, Chars, Loc).
check_chars_(L, _Orig, Loc) :- var(L), !,
    throw(error(instantiation_error, Loc)).
check_chars_([], _Orig, _Loc) :- !.
check_chars_([X|Xs], Orig, Loc) :- !,
    ( var(X) -> throw(error(instantiation_error, Loc))
    ; one_char_atom(X) -> check_chars_(Xs, Orig, Loc)
    ; throw(error(type_error(character, X), Loc))
    ).
check_chars_(_L, Orig, Loc) :-
    throw(error(type_error(list, Orig), Loc)).

% sub_atom/5: code-point-based slicing (Before/Length/After are counted
% in code points). The atom is decoded once and the relation expressed
% as list (de)composition.
:- redefining(sub_atom/5).
:- export(sub_atom/5).
sub_atom(Atom, Before, Length, After, SubAtom) :-
    ( var(Atom) -> throw(error(instantiation_error, sub_atom/5-1))
    ; \+ atom(Atom) -> throw(error(type_error(atom, Atom), sub_atom/5-1))
    ; chk_sub_count(Before, sub_atom/5-2),
      chk_sub_count(Length, sub_atom/5-3),
      chk_sub_count(After, sub_atom/5-4),
      atom_codes(Atom, Cps),
      append(Pre, Rest, Cps),  length(Pre, Before),
      append(Sub, Post, Rest), length(Sub, Length),
      length(Post, After),
      atom_codes(SubAtom, Sub)
    ).

chk_sub_count(V, _) :- var(V), !.
chk_sub_count(V, _) :- integer(V), V >= 0, !.
chk_sub_count(V, Loc) :- integer(V), !,
    throw(error(domain_error(not_less_than_zero, V), Loc)).
chk_sub_count(V, Loc) :-
    throw(error(type_error(integer, V), Loc)).

% atom_concat/3: concatenation is byte-safe (UTF-8 byte strings just
% concatenate), so it is delegated to the engine; only the decomposition
% mode (A3 bound) must split at code-point boundaries.
:- redefining(atom_concat/3).
:- export(atom_concat/3).
atom_concat(A1, A2, A3) :-
    ( nonvar(A1), nonvar(A2) ->
        atomic_basic:atom_concat(A1, A2, A3)
    ; nonvar(A3) ->
        atom_codes(A3, Cps),
        append(C1, C2, Cps),
        atom_codes(A1, C1),
        atom_codes(A2, C2)
    ; % not enough instantiated: let the engine raise the ISO error
      atomic_basic:atom_concat(A1, A2, A3)
    ).

% ---------------------------------------------------------------------------
%! # clause/2 (ISO, source-body aware)
%
% The iso_strict package uses the plain (non-source-preserving) dynamic
% predicates (library(dynamic)): a single engine clause store with the
% correct ISO "logical update view". Their clause/2 (dynamic_rt), however,
% returns the *executable* clause body, not the source: it is module-qualified
% at the functor level ('M:p'/N), control constructs carry a 'basiccontrol:'
% prefix, and a bare variable goal V is compiled to the pair
% 'internals:rt_module_exp(V,goal,M,...,X), hiord_rt:call(X)'.
%
% ISO clause/2 must yield the *source* body, so this wrapper reads the engine
% store and requalifies the executable body back to source form
% (requalify_body/3), relative to the predicate's own module M:
%
%   - strip the redundant 'M:' prefix from plain goals (leave foreign 'M2:'),
%   - strip 'basiccontrol:' from control constructs, recursing into subgoals,
%   - collapse the bare-variable-goal expansion back to call(V).
%
% (The "strip prefix == M" choice gives clean, context-relative bodies, as
% the ISO conformance tests expect; the ISO standard leaves it unspecified.)

:- meta_predicate clause(primitive(fact), ?).
:- redefining(clause/2).
:- export(clause/2).
clause(Head, _) :- var(Head), !,
    throw(error(instantiation_error, clause/2)).
clause(Head, _) :- \+ callable(Head), !,
    throw(error(type_error(callable, Head), clause/2)).
clause(_, Body) :- nonvar(Body), \+ callable(Body), !,
    throw(error(type_error(callable, Body), clause/2)).
clause(Head, _) :-
    '$predicate_property'(Head, _, Prop),
    Prop/\2 =:= 0, !,  % not dynamic: a static (private) procedure
    functor(Head, QF, A),
    ( module_split(QF, _, F) -> true ; F = QF ),
    throw(error(permission_error(access, private_procedure, F/A), clause/2)).
clause(Head, Body) :-
    functor(Head, QF, _),
    ( module_split(QF, M, _) -> true ; M = (-) ),
    '$current_clauses'(Head, Root),
    '$current_instance'(Head, RawBody, Root, _, no_block),
    '$unlock_predicate'(Root),
    requalify_body(RawBody, M, Body).

requalify_body(V, _M, V) :- var(V), !.
requalify_body(G, M, Out) :-
    functor(G, QF, A),
    ( module_split(QF, GM, GN) -> true ; GM = (-), GN = QF ),
    requalify_goal(GM, GN, A, G, M, Out).

% Control constructs (with 'basiccontrol:' prefix): recurse into subgoals.
requalify_goal(basiccontrol, ',', 2, G, M, Out) :- !,
    arg(1, G, A), arg(2, G, B),
    ( metavar_call(A, B, V) -> Out = call(V) % bare variable goal: rt_module_exp + call
    ; requalify_body(A, M, A1), requalify_body(B, M, B1), Out = (A1, B1)
    ).
requalify_goal(basiccontrol, ';', 2, G, M, (A1 ; B1)) :- !,
    arg(1, G, A), arg(2, G, B), requalify_body(A, M, A1), requalify_body(B, M, B1).
requalify_goal(basiccontrol, '->', 2, G, M, (A1 -> B1)) :- !,
    arg(1, G, A), arg(2, G, B), requalify_body(A, M, A1), requalify_body(B, M, B1).
requalify_goal(basiccontrol, (\+), 1, G, M, (\+ A1)) :- !,
    arg(1, G, A), requalify_body(A, M, A1).
requalify_goal(basiccontrol, N, 0, _G, _M, N) :- !. % true, fail, !
requalify_goal(basiccontrol, N, A, G, _M, Out) :- !, % other basiccontrol goals (=, ==, ...)
    functor(Out, N, A), requalify_copy_args(A, G, Out).
requalify_goal(hiord_rt, call, 1, G, M, call(A1)) :- !,
    arg(1, G, A), requalify_body(A, M, A1).
requalify_goal(GM, GN, A, G, M, Out) :-
    ( GM == M -> % strip the predicate's own-module prefix from a plain goal
        functor(Out, GN, A), requalify_copy_args(A, G, Out)
    ; Out = G    % bare (no prefix) or a foreign module: keep verbatim
    ).

% Recognise the compiled form of a bare variable goal V:
%   internals:rt_module_exp(V, goal, _M, _, _, X), hiord_rt:call(X)
% recovering V (which requalifies back to call(V)).
metavar_call(A, B, V) :-
    nonvar(A), functor(A, AF, 6), module_split(AF, internals, rt_module_exp),
    nonvar(B), functor(B, BF, 1), module_split(BF, hiord_rt, call),
    arg(6, A, X), arg(1, B, Y), X == Y,
    arg(1, A, V).

requalify_copy_args(0, _, _) :- !.
requalify_copy_args(I, From, To) :-
    arg(I, From, X), arg(I, To, X), I1 is I-1, requalify_copy_args(I1, From, To).

% ---------------------------------------------------------------------------
%! # asserta/1, assertz/1, assert/1, retract/1 (ISO, source-body aware)
%
% Like clause/2, these wrap the plain (single-store) dynamic predicates with
% ISO behaviour. They reuse the clause decomposition and error checks of
% library(dynamic_clauses) (type_error(callable,Culprit), permission errors)
% but WITHOUT its source-preserving shadow store, which has logical-update-view
% and store-consistency bugs (see core/lib/dynamic_clauses/KNOWN_BUGS.md).
% retract/1 recovers the source body of a matched clause with requalify_body/3
% instead of consulting a shadow copy.

clause_head_and_body((H :- B), _T, H, B) :- !.
clause_head_and_body(H, True, H, True).

% A body goal that is neither a variable nor callable is type_error(callable,_).
% Walk the control constructs to report the offending leaf as the culprit.
body_callable_culprit(B, _) :- var(B), !, fail.
body_callable_culprit(!, _) :- !, fail.
body_callable_culprit((A,B), C) :- !,
    ( body_callable_culprit(A, C) -> true ; body_callable_culprit(B, C) ).
body_callable_culprit((A;B), C) :- !,
    ( body_callable_culprit(A, C) -> true ; body_callable_culprit(B, C) ).
body_callable_culprit((A->B), C) :- !,
    ( body_callable_culprit(A, C) -> true ; body_callable_culprit(B, C) ).
body_callable_culprit((\+ A), C) :- !, body_callable_culprit(A, C).
body_callable_culprit(if(A,B,D), C) :- !,
    ( body_callable_culprit(A, C) -> true
    ; body_callable_culprit(B, C) -> true
    ; body_callable_culprit(D, C) ).
body_callable_culprit(_^A, C) :- !, body_callable_culprit(A, C).
body_callable_culprit(G, G) :- \+ callable(G).

% ISO head checks (no shadow head derivation): a number (or non-callable) head
% is type_error(callable,_); a static procedure is permission_error(modify,...).
check_head_iso(N, Spec) :- number(N), !,
    throw(error(type_error(callable, N), Spec)).
check_head_iso(H, Spec) :-
    '$predicate_property'(H, _, Prop), Prop/\2 =:= 0, !, % not dynamic, xref rt_exp.c
    functor(H, F, A),
    throw(error(permission_error(modify, static_procedure, F/A), Spec)).
check_head_iso(_H, _Spec).

decomp_assert_iso(Clause, _Term, Goal, _ClHead, _ClBody) :- var(Clause), !,
    throw(error(instantiation_error, Goal-1)).
decomp_assert_iso(Clause, _Term, Goal, _ClHead, _ClBody) :-
    clause_var_head(Clause), !, % var head: term_to_meta/2 would just fail (see retract)
    throw(error(instantiation_error, Goal-1)).
decomp_assert_iso(Clause, Term, Goal, ClHead, ClBody) :-
    term_to_meta(Cl, Clause),
    clause_head_and_body(Cl, 'basiccontrol:true', ClHead, ClBody),
    check_head_iso(ClHead, Goal-1),
    clause_head_and_body(Term, true, _, SrcBody0),
    ( wellformed_body(SrcBody0, +, _SrcBody) -> true
    ; body_callable_culprit(SrcBody0, Culprit) ->
        throw(error(type_error(callable, Culprit), Goal-1))
    ; throw(error(type_error(clause, Term), Goal-1))
    ),
    dynamic1(ClHead, Goal).

:- meta_predicate asserta(addterm(clause)).
:- redefining(asserta/1).
:- export(asserta/1).
asserta(Clause, Term) :-
    decomp_assert_iso(Clause, Term, asserta/1, ClHead, ClBody),
    '$compile_term'([ClHead|ClBody], Ptr),
    '$current_clauses'(ClHead, Root),
    '$inserta'(Root, Ptr).

:- meta_predicate assertz(addterm(clause)).
:- redefining(assertz/1).
:- export(assertz/1).
assertz(Clause, Term) :-
    decomp_assert_iso(Clause, Term, assertz/1, ClHead, ClBody),
    '$compile_term'([ClHead|ClBody], Ptr),
    '$current_clauses'(ClHead, Root),
    '$insertz'(Root, Ptr).

:- meta_predicate assert(addterm(clause)).
:- redefining(assert/1).
:- export(assert/1).
assert(Clause, Term) :-
    decomp_assert_iso(Clause, Term, assert/1, ClHead, ClBody),
    '$compile_term'([ClHead|ClBody], Ptr),
    '$current_clauses'(ClHead, Root),
    '$insertz'(Root, Ptr).

decomp_retract_iso(Clause, _Term, Goal, _ClHead, _SrcBodyPat) :- var(Clause), !,
    throw(error(instantiation_error, Goal-1)).
% A variable clause HEAD is instantiation_error (ISOcore#7.10.2). It must be
% caught here: a var head makes compile- and run-time meta-expansion fail, so
% the clause arrives unqualified and term_to_meta/2 (below) would just fail.
decomp_retract_iso(Clause, _Term, Goal, _ClHead, _SrcBodyPat) :-
    clause_var_head(Clause), !,
    throw(error(instantiation_error, Goal-1)).
decomp_retract_iso(Clause, Term, Goal, ClHead, SrcBodyPat) :-
    term_to_meta(Cl, Clause),
    clause_head_and_body(Cl, 'basiccontrol:true', ClHead, _ClBody),
    check_head_iso(ClHead, Goal-1),
    clause_head_and_body(Term, true, _, SrcBodyPat).

% The head of clause C is an unbound variable.
clause_var_head((H :- _)) :- !, var(H).
clause_var_head(H) :- var(H).

:- meta_predicate retract(addterm(retracting_clause)).
:- redefining(retract/1).
:- export(retract/1).
% Enumerate clauses on the single (executable) store under a logical-update-view
% snapshot ($current_instance); requalify each body to source form and unify it
% with the pattern body; erase the first match (backtrack into the snapshot for
% the rest).
retract(Clause, Term) :-
    decomp_retract_iso(Clause, Term, retract/1, ClHead, SrcBodyPat),
    functor(ClHead, QF, _),
    ( module_split(QF, M, _) -> true ; M = (-) ),
    '$current_clauses'(ClHead, Root),
    '$current_instance'(ClHead, RawBody, Root, Ptr, no_block),
    requalify_body(RawBody, M, SourceBody),
    ( SourceBody = SrcBodyPat ->
        '$erase'(Ptr), '$unlock_predicate'(Root)
    ; '$unlock_predicate'(Root), fail
    ).

% ---------------------------------------------------------------------------
%! # abolish/1 (ISO)
%
% Unlike library(dynamic)'s abolish/1, the ISO abolish/1 must refuse to
% abolish a STATIC procedure: it raises permission_error(modify,
% static_procedure, F/A) (ISOcore#8.9.4). The plain library(dynamic) abolish/1
% (and the engine '$abolish'/1 it uses) abolish ANY procedure, static
% included, which is what some Ciao internals rely on.
%
% NOTE: Ciao code that legitimately needs to abolish a *static* procedure must
% NOT call this ISO abolish/1; it should use a different, dedicated mechanism
% (today: the engine '$abolish'/1 or library(dynamic)'s abolish/1). A properly
% named internal predicate for "abolish regardless of dynamic/static" ought to
% be introduced for those uses, rather than weakening this ISO-conformant one.

:- meta_predicate abolish(spec).
:- redefining(abolish/1).
:- export(abolish/1).
abolish(Spec) :-
    term_to_meta(F/A, Spec), !,
    abolish_check_arity_iso(A),
    functor(Head, F, A),
    ( '$predicate_property'(Head, _, Prop), Prop/\2 =:= 0 -> % defined, not dynamic
        ( module_split(F, _, BareF) -> true ; BareF = F ),
        throw(error(permission_error(modify, static_procedure, BareF/A), abolish/1))
    ; % undefined (silent success) or dynamic (abolish it)
      '$abolish'(Head)
    ).
abolish(Spec) :-
    % term_to_meta/2 failed: Spec is a raw (malformed/incomplete) indicator.
    abolish_bad_spec_iso(Spec).

abolish_bad_spec_iso(Spec) :-
    ( var(Spec) -> throw(error(instantiation_error, abolish/1-1))
    ; Spec = N/A -> abolish_bad_indicator_iso(N, A)
    ; throw(error(type_error(predicate_indicator, Spec), abolish/1-1))
    ).

abolish_bad_indicator_iso(N, A) :-
    ( var(N) -> throw(error(instantiation_error, abolish/1-1))
    ; var(A) -> throw(error(instantiation_error, abolish/1-1))
    ; \+ atom(N) -> throw(error(type_error(atom, N), abolish/1-1))
    ; \+ integer(A) -> throw(error(type_error(integer, A), abolish/1-1))
    ; A < 0 -> throw(error(domain_error(not_less_than_zero, A), abolish/1-1))
    ; abolish_check_arity_iso(A)
    ).

% Predicate arity is bounded by the max_procedure_arity flag (not ISO)
abolish_check_arity_iso(A) :-
    current_prolog_flag(max_procedure_arity, Max),
    ( A > Max -> throw(error(representation_error(max_procedure_arity), abolish/1-1))
    ; true
    ).

