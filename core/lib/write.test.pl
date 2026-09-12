:- module('write.test', _, [assertions, nativeprops]).

:- doc(title, "Tests for term output").

:- doc(module, "Regression tests for the @pred{writeq/2} @rightarrow
   @pred{read/2} round trip when the @flag{write_strings} flag is on.

   Code lists hold bytes, but a stream is read back as UTF-8. A byte
   above @tt{0x7F} therefore survives the round trip only if it is
   written as part of a well-formed sequence: written on its own, or
   separated from the rest of its sequence by the closing quote, the
   reader decodes it as @tt{U+FFFD} and the term usually fails to parse
   altogether.

   This used to happen to every character whose encoding contains the
   byte @tt{0xA0} or @tt{0x85} (@tt{U+03A0}, @tt{U+2260}, @tt{U+2205},
   @tt{U+2605}, ...), because those two are the only bytes above
   @tt{0x7F} that @pred{printable_char/1} rejects, and rejecting one
   made the writer close the string and continue with the
   @tt{\"...\"||[...]} form, cutting a sequence in half. The decision is
   now taken per character rather than per byte, by
   @tt{printable_unit/3}.").

:- use_module(library(write), [writeq/2, write/2]).
:- use_module(library(read), [read/2]).
:- use_module(library(format_to_string), [format_to_string/3]).
:- use_module(library(system), [mktemp_in_tmp/2, delete_file/1]).
:- use_module(library(between), [between/3]).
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
:- doc(section, "Well-formed sequences are written literally").

:- test roundtrip(Cs) : (Cs = "plain ASCII text") + not_fails
   # "ASCII text.".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0xCE,0xA0,0' ,0'e]) + not_fails
   # "U+03A0 GREEK CAPITAL LETTER PI (CE A0): the A0 must not split the string.".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0xE2,0x89,0xA0,0' ,0'e]) + not_fails
   # "U+2260 NOT EQUAL TO (E2 89 A0).".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0xE2,0x88,0x85,0' ,0'e]) + not_fails
   # "U+2205 EMPTY SET (E2 88 85): the 85 must not split the string.".

:- test roundtrip(Cs) : (Cs = [0'c,0'h,0' ,0xE2,0x89,0xA4,0' ,0'e]) + not_fails
   # "U+2264 LESS-THAN OR EQUAL TO (E2 89 A4), which never had the bug.".

:- test roundtrip(Cs) : (Cs = [0'A,0xF0,0x9F,0x98,0x80,0'B]) + not_fails
   # "U+1F600, a four-byte sequence.".

% ---------------------------------------------------------------------------
:- doc(section, "Malformed sequences are written outside the string").

:- test roundtrip(Cs) : (Cs = [0'A,0xA0,0'B]) + not_fails
   # "A stray A0 is not valid UTF-8.".

:- test roundtrip(Cs) : (Cs = [0'A,0x85,0'B]) + not_fails
   # "A stray 85 is not valid UTF-8.".

:- test roundtrip(Cs) : (Cs = [0'A,0xCE,0'B]) + not_fails
   # "A lead byte with no continuation byte after it.".

:- test roundtrip(Cs) : (Cs = [0'A,0xE9,0'B]) + not_fails
   # "A Latin-1 accented byte, which is not valid UTF-8 on its own.".

:- test roundtrip(Cs) : (Cs = [0'A,0xC0,0x80,0'B]) + not_fails
   # "An overlong encoding of NUL, which the reader rejects.".

% ---------------------------------------------------------------------------
:- doc(section, "Exhaustive sweeps").

:- test all_lone_bytes + not_fails
   # "Every byte value between two ASCII letters.".

all_lone_bytes :-
    \+ ( between(0, 255, B), \+ roundtrip([0'A,B,0'B]) ).

:- test all_two_byte_seqs + not_fails
   # "Every well-formed two-byte UTF-8 sequence.".

all_two_byte_seqs :-
    \+ ( between(0xC2, 0xDF, B1), between(0x80, 0xBF, B2),
         \+ roundtrip([0'A,B1,B2,0'B]) ).

% ---------------------------------------------------------------------------
:- doc(section, "The two copies of the string writer agree").

:- pred same_in_format_to_string(Codes) # "@pred{format_to_string/3}
   carries its own copy of the term writer; check that it produces
   exactly what @pred{writeq/2} writes.".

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

:- test same_in_format_to_string(Cs) : (Cs = [0'c,0'h,0' ,0xCE,0xA0,0' ,0'e]) + not_fails
   # "U+03A0, written literally by both.".

:- test same_in_format_to_string(Cs) : (Cs = [0'A,0xCE,0'B]) + not_fails
   # "A malformed sequence, written outside the string by both.".
