:- module('write.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for term output").

:- doc(module, "Regression tests for the @pred{writeq/2} @rightarrow
   @pred{read/2} round trip when the @flag{write_strings} flag is on.

   Codes are characters.  A code that @pred{printable_char/1} accepts
   is written literally inside the string; any other (layout other
   than tab, newline and space, and the codes @tt{0xDC80}..@tt{0xDCFF}
   of bytes that are not valid UTF-8) is written outside it, in the
   @tt{\"...\"||[...]} form.  Either way the term reads back
   unchanged.").

:- use_module(library(write), [writeq/2, write/2, write_term/3]).
:- use_module(library(read), [read/2]).
:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(library(system), [mktemp_in_tmp/2, delete_file/1]).
:- use_module(library(between), [between/3]).
:- use_module(library(freeze), [freeze/2]).
:- use_module(engine(stream_basic)).
:- use_module(engine(io_basic), [get_code/2]).
:- use_module(engine(runtime_control), [push_prolog_flag/2, pop_prolog_flag/1]).

% ---------------------------------------------------------------------------

:- pred roundtrip(Codes) # "Write @tt{doc(@var{Codes})} to a file with
   strings enabled, read it back, and succeed only if it is unchanged.".

roundtrip(Codes) :-
    Term = doc(Codes),
    mktemp_in_tmp('writetestXXXXXX', File),
    write_to_file(File, Term),
    read_from_file(File, Term2),
    delete_file(File),
    Term == Term2.

write_to_file(File, Term) :-
    push_prolog_flag(write_strings, on),
    open(File, write, S),
    writeq(S, Term), write(S, '.'),
    close(S),
    pop_prolog_flag(write_strings).

read_from_file(File, Term) :-
    open(File, read, S),
    ( catch(read(S, T), _, fail) -> Term = T ; Term = '$syntax error' ),
    close(S).

% ---------------------------------------------------------------------------
:- doc(section, "Characters are written literally").

:- test roundtrip(Cs) : (Cs = "plain ASCII text") + not_fails
   # "ASCII text.".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0x3A0,0' ,0'e]) + not_fails
   # "U+03A0 GREEK CAPITAL LETTER PI.".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0x2260,0' ,0'e]) + not_fails
   # "U+2260 NOT EQUAL TO.".

:- test roundtrip(Cs) : (Cs = [0'A,0x1F600,0'B]) + not_fails
   # "U+1F600, four bytes in UTF-8.".

:- test roundtrip(Cs) : (Cs = "é€") + not_fails
   # "Characters written literally in the source.".

% ---------------------------------------------------------------------------
:- doc(section, "Other codes are written outside the string").

:- test roundtrip(Cs) : (Cs = [0'A,0xA0,0'B]) + not_fails
   # "U+00A0 NO-BREAK SPACE (layout).".

:- test roundtrip(Cs) : (Cs = [0'A,0x85,0'B]) + not_fails
   # "U+0085 NEXT LINE (layout).".

:- test roundtrip(Cs) : (Cs = [0'A,0xDCE9,0'B]) + not_fails
   # "The code of the byte E9 that is not valid UTF-8.".

:- test roundtrip(Cs) : (Cs = [0'A,0xDCE2,0xDC82,0xDCAC,0'B]) + not_fails
   # "Codes of bytes that would form a character if written raw.".

:- test roundtrip(Cs) : (Cs = [0'A,0,0'B]) + not_fails
   # "NUL.".

% ---------------------------------------------------------------------------
:- doc(section, "Exhaustive sweeps").

:- test all_codes_below_800 + not_fails
   # "Every code below 0x800 (one and two bytes in UTF-8) between two
      ASCII letters.".

all_codes_below_800 :-
    \+ ( between(0, 0x7FF, C), \+ roundtrip([0'A,C,0'B]) ).

:- test all_byte_codes + not_fails
   # "Every code of a byte that is not valid UTF-8.".

all_byte_codes :-
    \+ ( between(0xDC80, 0xDCFF, C), \+ roundtrip([0'A,C,0'B]) ).

% ---------------------------------------------------------------------------
:- doc(section, "format_to_string/3 agrees with writeq/2").

:- pred same_in_format_to_string(Codes) # "@pred{format_to_string/3}
   produces exactly what @pred{writeq/2} writes.".

same_in_format_to_string(Codes) :-
    Term = doc(Codes),
    mktemp_in_tmp('writetestXXXXXX', File),
    write_to_file(File, Term),
    file_codes(File, Written),
    delete_file(File),
    push_prolog_flag(write_strings, on),
    format_to_string("~q.", [Term], Formatted),
    pop_prolog_flag(write_strings),
    Written == Formatted.

file_codes(File, Codes) :-
    open(File, read, S),
    read_codes(S, Codes),
    close(S).

read_codes(S, Cs) :-
    get_code(S, C),
    ( C = -1 -> Cs = [] ; Cs = [C|Cs0], read_codes(S, Cs0) ).

:- test same_in_format_to_string(Cs) : (Cs = "plain ASCII text") + not_fails
   # "ASCII text.".

:- test same_in_format_to_string(Cs) : (Cs = [0'c,0'h,0' ,0x3A0,0' ,0'e]) + not_fails
   # "U+03A0, written literally by both.".

:- test same_in_format_to_string(Cs) : (Cs = [0'A,0xDCE9,0'B]) + not_fails
   # "The code of a byte that is not valid UTF-8, written outside the
      string by both.".

% ---------------------------------------------------------------------------
:- doc(section, "Write option variable_names/1").

:- pred written_with(Term, Opts, Codes) # "@pred{write_term/3} writes
   @var{Codes}.".

written_with(Term, Opts, Codes) :-
    mktemp_in_tmp('writetestXXXXXX', File),
    open(File, write, S),
    write_term(S, Term, Opts),
    close(S),
    file_codes(File, Codes0),
    delete_file(File),
    Codes0 == Codes.

:- test names_attributed + not_fails
   # "A variable with attributes; its goals do not run.".

names_attributed :-
    freeze(X, fail),
    written_with(f(X), [variable_names(['X'=X]), portrayed(true)], "f(X)").

:- test names_string_tail + not_fails
   # "The variable at the end of a string.".

names_string_tail :-
    push_prolog_flag(write_strings, on),
    written_with([0'a|X], [variable_names(['X'=X])], "\"a\"||X"),
    pop_prolog_flag(write_strings).

:- test names_spaces + not_fails
   # "Names are spaced as atoms.".

names_spaces :-
    VNs = [variable_names(['X'=X, (+)=Y])],
    written_with(- X, VNs, "-X"),
    written_with(1+Y, VNs, "1+ +"),
    written_with((X is X), VNs, "X is X").
