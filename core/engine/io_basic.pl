:- module(io_basic, [], [noprelude, assertions, nortchecks, nativeprops, isomodes]).

:- doc(title, "Basic input/output stream operations").

:- doc(author, "Daniel Cabeza").
:- doc(author, "Mats Carlsson").
:- doc(author, "Jose F. Morales").

:- doc(module, "This module provides the basic input/output operations
   on streams (byte/code input/output and canonical term output). Most
   predicates are provided in two versions: one that specifies the
   input or output stream as the first argument and a second which
   omits this argument and uses the current input or output stream.

   The @concept{ISO-Prolog} predicates for character input/output
   are provided in both versions, @tt{_code} and @tt{_char}.  The
   lexical class of a character is given by @pred{code_class/2}, and
   its type as in the reader by @pred{code_type/2} and
   @pred{char_type/2}.

   @begin{note}
   @bf{Character codes and UTF-8.} A character code is a Unicode code
   point, and text is read and written in UTF-8 (on streams, and in
   atom names, which hold UTF-8).  A byte that is not part of valid
   UTF-8 (a stray continuation byte, a truncated or overlong sequence,
   an encoded surrogate, a byte of Latin-1 text) reads as the code
   0xDC00 plus the byte (0xDC80..0xDCFF, low surrogates, which valid
   UTF-8 never encodes), and writing that code gives the byte back.  So
   any bytes decode and encode again to themselves: a file copied with
   @pred{get_code/2} and @pred{put_code/2} is unchanged, whatever it
   holds.  The other choices are to replace such a byte with U+FFFD,
   which loses it, or to raise an error, which makes such files
   unreadable as text.

   The price of the lossless mapping: a code 0xDC80..0xDCFF given
   explicitly (not read) is written as a byte too, and escaped bytes
   written next to each other may form a character.  E.g.,
   @tt{atom_codes(A, [0xDCE2,0xDC82,0xDCAC])} gives @tt{A = '€'} (the
   bytes E2 82 AC), whose codes are @tt{[8364]}; and joining the atom
   of the escaped byte E2 and that of the escaped bytes 82 AC with
   @pred{atom_concat/3} gives @tt{'€'}, of length 1, not 3.  Taking
   parts of an atom (@pred{sub_atom/5}, @pred{atom_concat/3} with the
   whole atom given) always agrees with its characters.
   @end{note}").

% NOTE: These are operations that new stream types should implement

:- use_module(engine(basiccontrol)).
:- use_module(engine(stream_basic)).

:- if(defined(optim_comp)).
:- '$native_include_c_source'(.(io_basic)).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section,"Code Input/Output").

:- export(get_code/2).
:- doc(get_code(Stream, Code), "Reads from @var{Stream} the next
   character and unifies @var{Code} with its character code.  At end of
   stream, unifies @var{Code} with the integer -1.").
:- trust pred get_code(+stream, ?int) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_code/2, [impnat=cinsnp(get2)]).
:- else.
:- impl_defined(get_code/2).
:- endif.

:- export(get_code/1).
:- doc(get_code(Code), "Behaves like @tt{current_input(S),
   get_code(S,Code)}.").
:- trust pred get_code(?int) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_code/1, [impnat=cinsnp(get)]).
:- else.
:- impl_defined(get_code/1).
:- endif.

:- export(get1_code/2).
:- doc(get1_code(Stream, Code), "Reads from @var{Stream} the next
   non-layout character (see @pred{code_class/2}) and unifies @var{Code}
   with its character code.  At end of stream, unifies @var{Code} with
   the integer -1.").
:- trust pred get1_code(+stream, ?int) + native.
:- if(defined(optim_comp)).
:- '$props'(get1_code/2, [impnat=cinsnp(get12)]).
:- else.
:- impl_defined(get1_code/2).
:- endif.

:- export(get1_code/1).
:- doc(get1_code(Code), "Behaves like @tt{current_input(S),
   get1_code(S,Code)}.").
:- trust pred get1_code(?int) + native.
:- if(defined(optim_comp)).
:- '$props'(get1_code/1, [impnat=cinsnp(get1)]).
:- else.
:- impl_defined(get1_code/1).
:- endif.

:- export(peek_code/2).
:- doc(peek_code(Stream, Code), "Unifies @var{Code} with the
   character code of the next character of @var{Stream}, leaving the
   stream position unaltered.  At end of stream, unifies @var{Code} with
   the integer -1.").
:- trust pred peek_code(+stream, ?int) + iso.
:- if(defined(optim_comp)).
:- '$props'(peek_code/2, [impnat=cinsnp(peek2)]).
:- else.
:- impl_defined(peek_code/2).
:- endif.

:- export(peek_code/1).
:- doc(peek_code(Code), "Behaves like @tt{current_input(S),
   peek_code(S,Code)}.").
:- trust pred peek_code(?int) + iso.
:- if(defined(optim_comp)).
:- '$props'(peek_code/1, [impnat=cinsnp(peek)]).
:- else.
:- impl_defined(peek_code/1).
:- endif.

:- export(skip_code/2).
:- doc(skip_code(Stream, Code), "Skips just past the next character
   code @var{Code} from @var{Stream}.").
:- trust pred skip_code(+stream, +int).
:- if(defined(optim_comp)).
:- '$props'(skip_code/2, [impnat=cinsnp(skip2)]).
:- else.
:- impl_defined(skip_code/2).
:- endif.

:- export(skip_code/1).
:- doc(skip_code(Code), "Behaves like @tt{current_input(S),
   skip_code(S,Code)}.").
:- trust pred skip_code(+int).
:- if(defined(optim_comp)).
:- '$props'(skip_code/1, [impnat=cinsnp(skip)]).
:- else.
:- impl_defined(skip_code/1).
:- endif.

:- export(skip_line/1).
:- doc(skip_line(Stream), "Skips from @var{Stream} the remaining
   input characters on the current line.  If the end of the stream is
   reached, the stream will stay at its end.  Portable among different
   operating systems.").
:- trust pred skip_line(+stream).
:- if(defined(optim_comp)).
:- '$props'(skip_line/1, [impnat=cinsnp(skip_line1)]).
:- else.
:- impl_defined(skip_line/1).
:- endif.

:- export('$skip_comment'/2).
:- doc('$skip_comment'(Kind, Stop), "(For the tokenizer) Skips from the
   current input the rest of a line comment (@var{Kind} 0) to its end,
   or of a block comment (@var{Kind} 1) to its next @tt{*}, and stops
   earlier at a bidirectional override.  @var{Stop} is the character
   that stopped it, or -1 at the end of the stream.").
:- trust pred '$skip_comment'(+int, ?int).
:- if(defined(optim_comp)).
:- '$props'('$skip_comment'/2, [impnat=cinsnp(skip_comment)]).
:- else.
:- impl_defined('$skip_comment'/2).
:- endif.

:- export(skip_line/0).
:- doc(skip_line, "Behaves like @tt{current_input(S), skip_line(S)}.").
:- trust pred skip_line.
:- if(defined(optim_comp)).
:- '$props'(skip_line/0, [impnat=cinsnp(skip_line)]).
:- else.
:- impl_defined(skip_line/0).
:- endif.

:- export(put_code/2).
:- doc(put_code(Stream, Code), "Outputs to @var{Stream} the
   character corresponding to character code @var{Code}.").
:- trust pred put_code(+stream, +int) + (iso, native, is_det).
:- if(defined(optim_comp)).
:- '$props'(put_code/2, [impnat=cbool(put2)]).
:- else.
:- impl_defined(put_code/2).
:- endif.

:- export(put_code/1).
:- doc(put_code(Code), "Behaves like @tt{current_output(S),
   put_code(S,Code)}.").
:- trust pred put_code(+int) + (iso, native, is_det).
:- if(defined(optim_comp)).
:- '$props'(put_code/1, [impnat=cbool(put)]).
:- else.
:- impl_defined(put_code/1).
:- endif.

:- export(nl/1).
:- doc(nl(Stream), "Outputs a newline character to @var{Stream}.
   Equivalent to @tt{put_code(Stream, 0'\\\\n)}.").
:- trust pred nl(+stream) + (iso, native, is_det, not_fails).
:- if(defined(optim_comp)).
:- '$props'(nl/1, [impnat=cbool(nl1)]).
:- else.
:- impl_defined(nl/1).
:- endif.

:- export(nl/0).
:- doc(nl, "Behaves like @tt{current_output(S), nl(S)}.").
:- trust pred nl + (iso, native, is_det, not_fails).
:- if(defined(optim_comp)).
:- '$props'(nl/0, [impnat=cbool(nl)]).
:- else.
:- impl_defined(nl/0).
:- endif.

:- export(tab/2).
:- doc(tab(Stream,Num), "Outputs @var{Num} spaces to @var{Stream}.").
:- trust pred tab(+stream,+int) + (native, is_det).
:- if(defined(optim_comp)).
:- '$props'(tab/2, [impnat=cbool(tab2)]).
:- else.
:- impl_defined(tab/2).
:- endif.

:- export(tab/1).
:- doc(tab(Num), "Behaves like @tt{current_output(S), tab(S,Num)}.").
:- trust pred tab(+int) + (native, is_det).
:- if(defined(optim_comp)).
:- '$props'(tab/1, [impnat=cbool(tab)]).
:- else.
:- impl_defined(tab/1).
:- endif.

:- export('$rune_punct'/3).
:- doc('$rune_punct'(Code, Kind, Partner), "(For the tokenizer and
   the writer) For a character @var{Code} beyond ASCII of class 5,
   @var{Kind} is 0 for a symbol that is an atom by itself, 1 for an
   opening bracket (@var{Partner} is its closing one), 2 for a closing
   bracket (@var{Partner} is its opening one), and 3 for a bracket
   with no pair (PIP 0112).").
:- trust pred '$rune_punct'(+int, ?int, ?int).
:- if(defined(optim_comp)).
:- '$props'('$rune_punct'/3, [impnat=cbool(rune_punct)]).
:- else.
:- impl_defined('$rune_punct'/3).
:- endif.

:- export('$mark_rune'/1).
:- doc('$mark_rune'(Code), "(For the tokenizer) @var{Code} continues
   a name but never starts a token: a combining mark, ZWNJ or ZWJ
   (PIP 0112, 4.4.2), of class 6 for @pred{code_class/2}.").
:- trust pred '$mark_rune'(+int).
:- if(defined(optim_comp)).
:- '$props'('$mark_rune'/1, [impnat=cbool(mark_rune)]).
:- else.
:- impl_defined('$mark_rune'/1).
:- endif.

:- export(code_class/2).
:- doc(code_class(Code,Class), "Unifies @var{Class} with an integer
   corresponding to the lexical class of the character whose code is
   @var{Code}, with the following correspondence:
   ```
    0 - layout (includes space, newline, tab)
    1 - small letter
    2 - capital letter (including '_')
    3 - digit
    4 - graphic (includes #$&*+-./:<=>?@^\\`~ )
    5 - punctuation (includes !;""'%(),[]{|} ), and the symbols
        beyond ASCII, which form atoms by themselves (e.g. ≤, €), and
        the brackets and quotes beyond ASCII (e.g. 〈, 〉, «, »)
    6 - extended identifier continuation
    7 - invalid
   ```
   Note that in @concept{ISO-Prolog} the back quote @tt{`} is a punctuation
   character, whereas in Ciao it is a graphic character.  Thus, if
   compatibility with @concept{ISO-Prolog} is desired, the programmer should
   not use this character in unquoted names.").
:- trust pred code_class(+int,?int).
:- if(defined(optim_comp)).
:- '$props'(code_class/2, [impnat=cbool(code_class)]).
:- else.
:- impl_defined(code_class/2).
:- endif.


:- export(code_type/2).
:- doc(code_type(Code, Type), "@var{Code} is a character code of type
   @var{Type}.  The types classify characters as the reader does (see
   @ref{Unicode source code}), as in the proposal PIP 0112 (Unicode
   support for Prolog):

   @begin{description}
   @item{@tt{prolog_layout}} A layout character: exactly
     @tt{Pattern_White_Space} (TAB, LF, VT, FF, CR, space, NEL, LRM,
     RLM, LS and PS).
   @item{@tt{prolog_end_of_line}} A character that ends a line: LF,
     VT, FF, CR, NEL (U+0085), LS (U+2028) and PS (U+2029).
   @item{@tt{end_of_line}} An end of line of ISO-Prolog: LF, VT, FF
     and CR.
   @item{@tt{pattern_syntax}} A character of the Unicode property
     @tt{Pattern_Syntax}, which never changes from one version of
     Unicode to another.
   @item{@tt{paren(Close)}} An opening bracket whose closing one is
     @var{Close}: @tt{(}, @tt{[}, @tt{@{}, and the bracket pairs beyond
     ASCII (e.g., @tt{〈} and @tt{〉}).
   @item{@tt{quote(Close)}} An opening quote whose closing one is
     @var{Close}: the ASCII quotes (@tt{'}, @tt{\"}, @tt{`}, closed by
     themselves), and the quote pairs beyond ASCII (e.g., @tt{«} and
     @tt{»}, @tt{‹} and @tt{›}; not the curly quotes).
   @item{@tt{prolog_var_start}} A character that starts a variable (a
     capital letter or @tt{_}).
   @item{@tt{prolog_atom_start}} A character that starts an atom of
     letters (a small letter).
   @item{@tt{prolog_identifier_continue}} A character that continues
     a name (a letter, a digit, @tt{_}, or another character that only
     continues names).
   @item{@tt{prolog_symbol}} A symbol character (those that glue, as
     in @tt{==}).
   @end{description}

   With an unbound @var{Code}, only @tt{paren(Close)} and
   @tt{quote(Close)} with a bound @var{Close} are accepted: they give
   the opening one.").
:- trust pred code_type(?int, +term).
:- if(defined(optim_comp)).
:- '$props'(code_type/2, [impnat=cbool(code_type)]).
:- else.
:- impl_defined(code_type/2).
:- endif.

:- export(char_type/2).
:- doc(char_type(Char, Type), "@var{Char} is a character of type
   @var{Type}, as in @pred{code_type/2} (in @tt{paren(Close)} and
   @tt{quote(Close)}, @var{Close} is a character too).").
:- trust pred char_type(?atm, +term).
:- if(defined(optim_comp)).
:- '$props'(char_type/2, [impnat=cbool(char_type)]).
:- else.
:- impl_defined(char_type/2).
:- endif.

:- export(string_bytes/2).
:- doc(string_bytes(String,Bytes), "@var{Bytes} is the list of the
   bytes that encode the character codes of @var{String} in UTF-8.  A
   byte that is not part of valid UTF-8 is the code 0xDC00 plus the
   byte, and encodes as that byte, so that any list of bytes decodes
   and encodes again to itself.").

:- trust pred string_bytes(+string,?list(int)).
:- trust pred string_bytes(?string,+list(int)).
:- if(defined(optim_comp)).
:- '$props'(string_bytes/2, [impnat=cbool(prolog_string_bytes)]).
:- else.
:- impl_defined(string_bytes/2).
:- endif.

:- export(getct/2).
:- doc(getct(Code, Type), "Reads from the current input stream the
   next character, unifying @var{Code} with its character code, and
   @var{Type} with its lexical class.  At end of stream, unifies both
   @var{Code} and @var{Type} with the integer -1.  Equivalent to
   @begin{verbatim}
   get(Code), (Code = -1 -> Type = -1 ; code_class(Code,Type))
   @end{verbatim}").
:- trust pred getct(?int, ?int).
:- if(defined(optim_comp)).
:- '$props'(getct/2, [impnat=cinsnp(getct)]).
:- else.
:- impl_defined(getct/2).
:- endif.

:- export(getct1/2).
:- doc(getct1(Code, Type), "Reads from the current input stream the
   next non-layout character, unifying @var{Code} with its character
   code, and @var{Type} with its lexical class (which will be nonzero).
   At end of stream, unifies both @var{Code} and @var{Type} with the
   integer -1.  Equivalent to
   @begin{verbatim}
   get1(Code), (Code = -1 -> Type = -1 ; code_class(Code,Type))
   @end{verbatim}").
:- trust pred getct1(?int, ?int).
:- if(defined(optim_comp)).
:- '$props'(getct1/2, [impnat=cinsnp(getct1)]).
:- else.
:- impl_defined(getct1/2).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section,"Character Input/Output").

:- export(get_char/2).
:- doc(get_char(Stream, Char), "Reads from @var{Stream} the next
   character and unifies @var{Char} with it (a one-character atom).  At
   end of stream, unifies @var{Char} with @tt{end_of_file}.").
:- trust pred get_char(+stream, ?atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_char/2, [impnat=cinsnp(get_char2)]).
:- else.
:- impl_defined(get_char/2).
:- endif.

:- export(get_char/1).
:- doc(get_char(Char), "Behaves like @tt{current_input(S),
   get_char(S,Char)}.").
:- trust pred get_char(?atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_char/1, [impnat=cinsnp(get_char1)]).
:- else.
:- impl_defined(get_char/1).
:- endif.

:- export(peek_char/2).
:- doc(peek_char(Stream, Char), "Unifies @var{Char} with the next
   character of @var{Stream} (or @tt{end_of_file}), leaving the
   character in the stream.").
:- trust pred peek_char(+stream, ?atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(peek_char/2, [impnat=cinsnp(peek_char2)]).
:- else.
:- impl_defined(peek_char/2).
:- endif.

:- export(peek_char/1).
:- doc(peek_char(Char), "Behaves like @tt{current_input(S),
   peek_char(S,Char)}.").
:- trust pred peek_char(?atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(peek_char/1, [impnat=cinsnp(peek_char1)]).
:- else.
:- impl_defined(peek_char/1).
:- endif.

:- export(put_char/2).
:- doc(put_char(Stream, Char), "Outputs the character @var{Char}
   (a one-character atom) to @var{Stream}.").
:- trust pred put_char(+stream, +atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(put_char/2, [impnat=cbool(put_char2)]).
:- else.
:- impl_defined(put_char/2).
:- endif.

:- export(put_char/1).
:- doc(put_char(Char), "Behaves like @tt{current_output(S),
   put_char(S,Char)}.").
:- trust pred put_char(+atm) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(put_char/1, [impnat=cbool(put_char1)]).
:- else.
:- impl_defined(put_char/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section,"Byte Input/Output").

:- export(get_byte/2).
:- doc(get_byte(Stream, Byte), "Reads from @var{Stream} the next byte
   and unifies it with @var{Byte}.  At end of stream, unifies
   @var{Byte} with the integer -1.").
:- trust pred get_byte(+stream, ?int) + (iso, native).
%:- trust pred get_byte(+stream, ?in_byte) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_byte/2, [impnat=cinsnp(get_byte2)]).
:- else.
:- impl_defined(get_byte/2).
:- endif.

:- export(get_byte/1).
:- doc(get_byte(Byte), "Behaves like @tt{current_input(S),
   get_byte(S,Byte)}.").
:- trust pred get_byte(?int) + (iso, native).
%:- trust pred get_byte(?in_byte) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(get_byte/1, [impnat=cinsnp(get_byte1)]).
:- else.
:- impl_defined(get_byte/1).
:- endif.

:- export(peek_byte/2).
:- doc(peek_byte(Stream, Byte), "Unifies @var{Byte} with the next byte
   of @var{Stream}, leaving the stream position unaltered.  At end of
   stream, unifies @var{Byte} with the integer -1.").
:- trust pred peek_byte(+stream, ?int) + iso.
:- if(defined(optim_comp)).
:- '$props'(peek_byte/2, [impnat=cinsnp(peek_byte2)]).
:- else.
:- impl_defined(peek_byte/2).
:- endif.

:- export(peek_byte/1).
:- doc(peek_byte(Byte), "Behaves like @tt{current_input(S),
   peek_byte(S,Byte)}.").
:- trust pred peek_byte(?int) + iso.
:- if(defined(optim_comp)).
:- '$props'(peek_byte/1, [impnat=cinsnp(peek_byte1)]).
:- else.
:- impl_defined(peek_byte/1).
:- endif.

:- export(put_byte/2).
:- doc(put_byte(Stream, Byte), "Outputs to @var{Stream} the byte
   @var{Byte}.").
:- trust pred put_byte(+stream, +int) + (iso, native).
%:- trust pred put_byte(+stream, +byte) + (iso, native).
:- if(defined(optim_comp)).
:- '$props'(put_byte/2, [impnat=cbool(put_byte2)]).
:- else.
:- impl_defined(put_byte/2).
:- endif.

:- export(put_byte/1).
:- doc(put_byte(Byte), "Behaves like @tt{current_output(S),
   put_byte(S,Byte)}.").
:- trust pred put_byte(+int) + (iso, native, is_det).
%:- trust pred put_byte(+byte) + (iso, native, is_det).
:- if(defined(optim_comp)).
:- '$props'(put_byte/1, [impnat=cbool(put_byte1)]).
:- else.
:- impl_defined(put_byte/1).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Stream properties").

:- export(at_end_of_stream/1).
:- doc(at_end_of_stream(Stream), "@var{Stream} has a stream position
   end-of-stream or past-end-of-stream. This predicate is provided for
   ISO compatibility, but its usage is discouraged, since it cannot
   reliably detect that no more data is available in the stream (e.g.,
   without blocking). Use @pred{peek_byte/2} or @pred{peek_code/2}
   instead.").
% NOTE: Not compatible with other ISO implementations what require
% implicitly peeking stream data
:- trust pred at_end_of_stream(+stream) + iso.
:- if(defined(optim_comp)).
:- '$props'(at_end_of_stream/1, [impnat=cbool(at_end_of_stream1)]).
:- else.
:- impl_defined(at_end_of_stream/1).
:- endif.

:- export(at_end_of_stream/0).
:- doc(at_end_of_stream, "Behaves like @tt{current_input(S),
   at_end_of_stream(S)}.").
:- trust pred at_end_of_stream + iso.
:- if(defined(optim_comp)).
:- '$props'(at_end_of_stream/0, [impnat=cbool(at_end_of_stream0)]).
:- else.
:- impl_defined(at_end_of_stream/0).
:- endif.

% ---------------------------------------------------------------------------
:- doc(section, "Terms Input/Output").

:- export(display/2).
:- doc(display(Stream, Term), "Displays @var{Term} onto
   @var{Stream}.  Lists are output using list notation, the other
   compound terms are output in functional notation.  Similar to
   @tt{write_term(Stream, Term, [ignore_ops(ops)])}, except that 
   curly bracketed notation is not used with @tt{@{@}/1}, and
   the @flag{write_strings} flag is not honored.").
:- trust pred display(+stream,@term) + native.
:- if(defined(optim_comp)).
:- '$props'(display/2, [impnat=cbool(prolog_display2)]).
:- else.
:- impl_defined(display/2).
:- endif.

:- export(display/1).
:- doc(display(Term), "Behaves like @tt{current_output(S),
   display(S,Term)}.").
:- trust pred display(@term) + native.
:- if(defined(optim_comp)).
:- '$props'(display/1, [impnat=cbool(prolog_display)]).
:- else.
:- impl_defined(display/1).
:- endif.

:- export(displayq/2).
:- doc(displayq(Stream, Term), "Similar to @tt{display(Stream, Term)},
   but atoms and functors that can't be read back by @pred{read_term/3}
   are quoted.  Thus, similar to
   @tt{write_term(Stream, Term, [quoted(true), ignore_ops(ops)])}, with the
   same exceptions as @pred{display/2}.").
:- trust pred displayq(+stream,@term).
:- if(defined(optim_comp)).
:- '$props'(displayq/2, [impnat=cbool(prolog_displayq2)]).
:- else.
:- impl_defined(displayq/2).
:- endif.

:- export(displayq/1).
:- doc(displayq(Term), "Behaves like @tt{current_output(S),
   displayq(S,Term)}.").
:- trust pred displayq(@term).
:- if(defined(optim_comp)).
:- '$props'(displayq/1, [impnat=cbool(prolog_displayq)]).
:- else.
:- impl_defined(displayq/1).
:- endif.

:- export('$format_print_float'/3). % internal predicate
:- if(defined(optim_comp)).
:- '$props'('$format_print_float'/3, [impnat=cbool(prolog_format_print_float)]).
:- else.
:- impl_defined('$format_print_float'/3).
:- endif.

:- export('$format_print_integer'/3). % internal predicate
:- if(defined(optim_comp)).
:- '$props'('$format_print_integer'/3, [impnat=cbool(prolog_format_print_integer)]).
:- else.
:- impl_defined('$format_print_integer'/3). 
:- endif.

:- if(defined(optim_comp)).
:- export('$display_string'/1). % internal predicate
:- '$props'('$display_string'/1, [impnat=cbool(prolog_display_string)]).
:- endif.

:- export('$raw_copy_stdout'/1). % internal predicate
:- if(defined(optim_comp)).
:- '$props'('$raw_copy_stdout'/1, [impnat=cbool(raw_copy_stdout)]).
:- else.
:- impl_defined('$raw_copy_stdout'/1).
:- endif.
