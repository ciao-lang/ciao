:- module(iso_char,
    [char_code/2, atom_chars/2, number_chars/2,char_codes/2,
     get_char/1, get_char/2,
     peek_char/1, peek_char/2,
     put_char/1, put_char/2], [assertions,isomodes]).

:- doc(title, "ISO Chars").

:- doc(author, "The Ciao Development Team").

:- doc(author, "Daniel Cabeza").
:- doc(author, "Edison Mera (documentation)").
:- doc(author, "Manuel Hermenegildo (minor mods)").

:- doc(module, "This module provides some basic predicates according
   to the ISO specification of char manipulation.").

:- use_module(engine(stream_basic), [stream/1]).
:- use_module(engine(io_basic)).

:- pred char_code(+atm, ?character_code) + iso.
:- pred char_code(-atm, +character_code) + iso.

:- doc(char_code(Char,Code), "Succeeds iff the character code of
   the one char atom @var{Char} is @var{Code}.").

char_code(Char, Code) :-
    ( var(Char), var(Code) ->
        throw(error(instantiation_error, char_code/2))
    ; nonvar(Char), \+ one_char_atom(Char) ->
        throw(error(type_error(character, Char), char_code/2-1))
    ; nonvar(Code), \+ integer(Code) ->
        throw(error(type_error(integer, Code), char_code/2-2))
    ; nonvar(Code), Code < 0 ->
        throw(error(representation_error(character_code), char_code/2-2))
    ; atom_codes(Char, [Code]) % Char given: derive Code; Code given: derive Char
    ).

one_char_atom(X) :- atom(X), atom_length(X, 1).

% Corrected assertions:
:- pred atom_chars(+atm,?list(atm)) + iso.
:- pred atom_chars(-atm,+list(atm)) + iso.

% Were wrong:
% :- pred atom_chars(+atm,?list(character_code)) + iso.
% :- pred atom_chars(-atm,+list(character_code)) + iso.

:- doc(atom_chars(Atom,Chars), "Succeeds iff @var{Chars} is a list
   whose elements are the one-char atoms whose names are the
   successive characters of the name of atom @var{Atom}").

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

% Check that Chars is a proper list of one-char atoms; otherwise raise
% the corresponding ISO error (instantiation for a partial list or a
% var element, type_error(list,_) for an improper list, and
% type_error(character,_) for a non-character element).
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


:- pred number_chars(+num, ?list(atm)) + iso.
:- pred number_chars(-num, +list(atm)) + iso.

:- doc(number_chars(Number,Chars),"Success iff @var{Chars} is a
   list whose elements are the one-char atoms corresponding to a
   character sequence of @var{Number} which could be output").

number_chars(Number, Chars) :-
    ( nonvar(Number) ->
        ( number(Number) -> number_codes(Number, S), char_codes(Chars, S)
        ; throw(error(type_error(number, Number), number_chars/2-1))
        )
    ; var(Chars) -> throw(error(instantiation_error, number_chars/2))
    ; check_chars(Chars, number_chars/2-2),
      char_codes(Chars, S),
      % number_chars/2 must share number_codes/2 parsing (radix, 0'c,
      % layout), so route through /2 (not the strict /3). A malformed
      % S makes /2 fail today and (after the planned C change) throw a
      % syntax_error; in either case report it with number_chars/2
      % context.
      ( catch(number_codes(Number0, S), error(syntax_error(_),_), fail) ->
          Number = Number0
      ; throw(error(syntax_error(illegal_number), number_chars/2))
      )
    ).


:- pred char_codes(+list(atm), ?list(character_code)).
:- pred char_codes(-list(atm), +list(character_code)).

char_codes([], []).
char_codes([Char|Chars],[C|Cs]) :-
    char_code(Char, C),
    char_codes(Chars, Cs).

get_char(C) :-
    check_in_character(C, get_char/1-1),
    get_code(B),
    code_to_char_or_eof(B,C).

% (checked before reading, as ISO says)
check_in_character(C, _) :- var(C), !.
check_in_character(end_of_file, _) :- !.
check_in_character(C, _) :- one_char_atom(C), !.
check_in_character(C, Where) :-
    throw(error(type_error(in_character, C), Where)).

code_to_char_or_eof(-1, C) :- !, C = end_of_file.
code_to_char_or_eof(B, C) :- char_code(C, B).

:- pred get_char(@stream, ?atm) + iso.

:- doc(get_char(Stream, Char), "Is true iif @var{Char} unifies
   with the next character to be input from the target
   @var{Stream}.").

get_char(S,C) :-
    check_in_character(C, get_char/2-2),
    get_code(S,B),
    code_to_char_or_eof(B,C).

:- pred peek_char(?atm) + iso # "Similar to @pred{peek_code/1},
   but using char instead of code.".

peek_char(C) :-
    check_in_character(C, peek_char/1-1),
    peek_code(B),
    code_to_char_or_eof(B,C).

:- pred peek_char(@stream, ?atm) + iso # "Similar to
   @pred{peek_code/2}, but using char instead of code.".

peek_char(S,C) :-
    check_in_character(C, peek_char/2-2),
    peek_code(S,B),
    code_to_char_or_eof(B,C).

:- pred put_char(+atm) + iso # "Similar to @pred{put_code/1},
   but using char instead of code.".

put_char(C)   :- char_code(C,B), put_code(B).

:- pred put_char(@stream, +atm) + iso # "Similar to
   @pred{put_code/2}, but using char instead of code.".

put_char(S,C) :- char_code(C,B), put_code(S,B).
