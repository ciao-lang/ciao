:- module(tokenize, [], [assertions, define_flag]).

:- doc(title, "Tokenizer").
:- doc(author, "The Ciao Development Team").
:- doc(author, "Jose F. Morales (curly blocks, Unicode source support)").

:- doc(module, "This module defines the tokenizer for Ciao.  In
   addition to optional flags, the main differences w.r.t. the ISO-Prolog
   standard are:

   @begin{itemize}
   @item @tt{`} is a graphic char, there are no @tt{back_quoted_strings}.
   @item @tt{\\\\} followed by any layout char (not only
     @tt{new_line}) in a string is a @tt{continuation_escape_sequence}.
   @item @tt{\\\\^} starts a @tt{control_escape_char} in a string.
   @item @tt{\\\\c} skips layout in a string.
   @item @tt{\\\\e} = @tt{ESC}, @tt{\\\\d} = @tt{DEL}, @tt{\\\\s} = @tt{SPACE}.
   @item Any other character after @tt{\\\\} is a syntax error (as in
     ISO); with the flag @tt{character_escapes} set to @tt{sicstus},
     the backslash is dropped instead (@tt{'a\\\\qb'} is @tt{aqb}).
   @item @tt{13'23} is 23 in base 13 (same for other bases).
   @item @tt{0'}@tt{'} is accepted as @tt{0'}@tt{'}@tt{'} (if not followed by @tt{'}).
   @item Quoted atoms and strings support Unicode escape
     @tt{\\\\uDDDD} (exactly four hexadecimal digits) and
     @tt{\\\\UDDDDDDDD} (exactly eight hexadecimal digits), for a
     Unicode code point that is not a surrogate.
   @item Support for Unicode identifiers (see @ref{Unicode source code}).
   @end{itemize}

   @section{Unicode source code}

   @cindex{unicode}

   Beyond ASCII, the tokenizer classifies characters by their Unicode
   properties, following the
   @href{https://unicode.org/reports/tr31/}{Unicode Standard Annex 31}
   and the proposal PIP 0112 (Unicode support for Prolog).  The
   version of Unicode is given by the flag
   @tt{unicode_syntax_version}.

   @begin{itemize}
   @item Identifiers begin with an @tt{XID_Start} character, and go on
     with @tt{XID_Continue} characters (see the Unicode Derived Core
     Properties) and the super- and subscript digits (@tt{²},
     @tt{₁}, ...).  Variables are those identifiers that begin with a
     character of category @tt{Lu} (or with @tt{_}).
   @item A combining mark (category @tt{Mn} or @tt{Mc}), ZWNJ or ZWJ
     continues a name, but never begins a token.  Other characters
     that only continue names (e.g., digits of other scripts) are
     atoms by themselves at the beginning of a token.
   @item Layout is exactly @tt{Pattern_White_Space}: TAB, LF, VT, FF,
     CR, space, NEL (U+0085), LRM (U+200E), RLM (U+200F), LS (U+2028)
     and PS (U+2029).  LF, VT, FF, CR, NEL, LS and PS end a line: they
     end @tt{%} comments, and @pred{line_count/2} counts them (CR LF
     ends one line).  Other spaces, such as NBSP (U+00A0), are not
     layout.
   @item Symbols and punctuation (categories @tt{Sm}, @tt{Sc},
     @tt{Sk}, @tt{So}, @tt{Pc}, @tt{Pd}, @tt{Po}) are atoms by
     themselves, as @tt{!} and @tt{;}: they do not glue with the
     characters next to them (@tt{≤≤} is two atoms).  ASCII symbol
     characters glue as in ISO-Prolog (@tt{==}, @tt{=..}).
   @item Opening and closing punctuation (categories @tt{Ps} and
     @tt{Pe}) that are a pair in the Unicode file
     @tt{BidiMirroring.txt} read as @tt{@{@}} does: @tt{〈T〉} is
     @tt{'〈〉'(T)}, and @tt{〈〉} is the atom @tt{'〈〉'}.  An unmatched
     or mismatched one, or one with no pair, is a syntax error.
   @item Initial and final punctuation (categories @tt{Pi} and
     @tt{Pf}) that are a pair in @tt{BidiMirroring.txt} quote a text:
     @tt{«a b»} is @tt{'«»'(T)},
     where @tt{T} is the term of @tt{\"a b\"} by the flag
     @tt{double_quotes}.  Escapes are as in @tt{\"...\"}, but the
     closing quote is not doubled: it ends the text, and is written
     @tt{\\\\»} inside it.  An unterminated text, or a closing quote
     alone, is a syntax error.  The curly quotes @tt{‘’} and @tt{“”}
     are not quote pairs (they are symbols): editors write them for
     @tt{'} and @tt{\"}, and such text would read as something else
     instead of being an error.
   @item The bidirectional overrides and isolates (U+202A..202E,
     U+2066..2069) are a syntax error wherever they are written as is,
     also in quoted text and comments (they can make the text shown
     differ from the text read); in quoted text they can be written as
     escapes (@tt{\\\\x202E\\\\}).
   @item Any other character outside quotes (e.g., a control character,
     a format character, an unassigned code point) is a syntax error,
     @tt{illegal character}.
   @end{itemize}

   With the flag @tt{unicode_atoms} set to @tt{reject} (the default is
   @tt{accept}), or the option @tt{unicode_atoms(reject)} of
   @pred{read_term/3}, an unquoted atom with a character beyond ASCII
   (e.g., @tt{café} or @tt{≤}) is a syntax error; quoted atoms and
   strings are not affected.  This keeps a source text in ASCII names,
   e.g., to read it in systems without Unicode identifiers.
   ").

:- use_module(engine(runtime_control), [current_prolog_flag/2]).
:- use_module(engine(stream_basic)).
:- use_module(engine(io_basic)).
:- use_module(engine(internals)).
:- use_module(library(read), [second_prompt/2]).
:- use_module(library(dict)).
:- use_module(library(lists), [length/2]).

:- set_prolog_flag(multi_arity_warnings, off).

define_flag(character_escapes, [iso, sicstus, off], iso).
define_flag(doccomments, [on, off], off).
define_flag(unicode_atoms, [accept, reject], accept).

% Existing tokens:
%    atom(atom)
%    badatom(string)
%    illegal_character(code) % a character outside every syntax class
%    bidi_override(code) % a bidirectional override outside escapes
%    unknown_escape(code) % the character after the backslash of an unknown escape (an error)
%    open_bracket(code, code) % an opening bracket beyond ASCII, and its closing one
%    close_bracket(code) % a closing bracket beyond ASCII
%    unpaired_bracket(code) % a bracket with no pair (an error)
%    non_ascii_atom(atom) % an unquoted atom beyond ASCII, when unicode_atoms is reject (an error)
%    quoted_pair(code, code, string) % a quote beyond ASCII, its text, and its closing quote
%    close_quote(code) % a closing quote beyond ASCII alone (an error)
%    number(number)
%    string(string)
%    var(term,string)
%    '/* ...'
%    ',' | '(' | ' (' | ')' | '[' | ']' | '|' | '{' | '}'
%    '.' % end of term 

:- export(token/1).
:- prop token(T) + regtype.
token(atom(A)):- atm(A).
token(badatom(S)):- string(S).
token(illegal_character(C)):- int(C).
token(bidi_override(C)):- int(C).
token(unknown_escape(C)):- int(C).
token(open_bracket(C, D)):- int(C), int(D).
token(close_bracket(C)):- int(C).
token(unpaired_bracket(C)):- int(C).
token(non_ascii_atom(A)):- atm(A).
token(quoted_pair(C, D, S)):- int(C), int(D), string(S).
token(close_quote(C)):- int(C).
token(number(N)):- num(N).
token(string(S)):- string(S).
token(var(T,S)):- term(T), string(S).
token('/* ...').
token(',').
token('(').
token(' (').
token(')').
token('[').
token(']').
token('|').
token('{').
token('}').
token('.').

% See io_basic:code_class/2 documentation for the available character
% types retured by getct1/2 and getct/2.

:- export(read_tokens/2).
:- pred read_tokens(TokenList, Dictionary) 
    => (list(token,TokenList), dictionary(Dictionary)).

read_tokens(TokenList, Dictionary) :-
    read_tokens(TokenList, Dictionary, _).

:- export(read_tokens/3).
:- pred read_tokens(TokenList, Dictionary, Order) 
    => (list(token,TokenList), dictionary(Dictionary))
# "As @pred{read_tokens/2}; @var{Order} has a pair @tt{Name-Node} for
   each variable name entered into @var{Dictionary}, in the order of
   its first occurrence (@var{Node} is its value in the dictionary).
   @var{Order} is open-ended, or ends in @tt{[]} if the tokenizer
   stopped at a curly block (flag @tt{read_curly_blocks}).".

read_tokens(TokenList, Dictionary, Order) :-
    getct1(Ch, Type),
    second_prompt(SP, SP),
    '$prompt'(Old, SP),
    read_tokens(Type, Ch, Dictionary, Order, TokenList),
    '$prompt'(_, Old).

% The only difference between read_tokens_after_layout(Typ, Ch, D, Tokens)
% and read_tokens/4 is what they do when Ch is "(".  The former finds the
% token to be ' (', while the later finds the token to be '('.  This is
% how the parser can tell whether <atom> <paren> must be an operator
% application or an ordinary function symbol application.

read_tokens_after_layout(5, 0'(, Dict, Order, Tokens) :- !,
    getct1(NextCh, NextTyp),
    ( NextCh = 0') ->
        Tokens = [atom('()')|Tokens_],
        getct(NextCh2, NextTyp2),
        read_tokens(NextTyp2, NextCh2, Dict, Order, Tokens_)
    ;
        Tokens = [' ('|Tokens_],
        read_tokens(NextTyp, NextCh, Dict, Order, Tokens_)
    ).
read_tokens_after_layout(Typ, Ch, Dict, Order, Tokens) :-
    read_tokens(Typ, Ch, Dict, Order, Tokens).

read_tokens(-1, _, _, _, []).                   % end of file
read_tokens(0, _, Dict, Order, Tokens) :-       % layout
    getct1(NextCh, NextTyp),
    read_tokens_after_layout(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(1, Ch0, Dict, Order, [Atom|Tokens]) :-  % small letter: atom
    S = [Ch0|S0],
    getct(Ch, Typ),
    read_name(Typ, Ch, S0, NextCh, NextTyp),
    atom_token(S, Atom0),
    ( Atom0 = atom(A), \+ '$atom_is_ascii'(A) ->
        unquoted_atom_token(A, Atom)
    ; Atom = Atom0
    ),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(2, Ch0, Dict, Order, [var(Var,S)|Tokens]) :- % capital letter: variable
    S = [Ch0|S0],
    getct(Ch, Typ),
    read_name(Typ, Ch, S0, NextCh, NextTyp),
    ( S = "_" ->                             % anonymous variable
        Order1 = Order
    ; var_node(Dict, S, Var, Order, Order1) % lookup/enter in dictionary
    ),
    read_tokens(NextTyp, NextCh, Dict, Order1, Tokens).
read_tokens(3, Ch, Dict, Order, [number(N)|Tokens]) :-  % number
    read_number(Ch, N, Dict, Order, Tokens).  % reads continuation too.
read_tokens(4, 0'/, Dict, Order, Tokens) :- !,   % comment if an '*' follows
    getct(NextCh, NextTyp),
    read_possible_comment(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(4, 0'., Dict, Order, Tokens) :- !,   % end token or graphic atom
    getct(NextCh, NextTyp),         
    read_fullstop(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(4, Ch, Dict, Order, [Atom|Tokens]) :-  % graphic atom
    S = [Ch|Chars],
    getct(AnotherCh, Typ),
    read_symbol(Typ, AnotherCh, Chars, NextCh, NextTyp),
    atom_token(S, Atom),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(5, Ch, Dict, Order, Tokens) :-
    ( Ch > 0x7F -> % beyond ASCII: a symbol, a bracket or a quote (PIP 0112, 4.2, 4.3)
        '$rune_punct'(Ch, Kind, Partner),
        read_tokens_punct(Kind, Ch, Partner, Dict, Order, Tokens)
    ; read_tokens_solo(Ch, Dict, Order, Tokens)
    ).

read_tokens(7, Ch, Dict, Order, [Error|Tokens]) :- !,
    % A character outside every syntax class (PIP 0112, 4.4.2): an
    % error token, and the clause is read to its end
    ( bidi_override(Ch) -> Error = bidi_override(Ch)
    ; Error = illegal_character(Ch)
    ),
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens(6, Ch, Dict, Order, [Token|Tokens]) :- !,
    % Other Unicode XID_Continue is treated as 'solo' when it appears
    % as first character, but for the combining marks, ZWNJ and ZWJ,
    % which never start a token (PIP 0112, 4.4.2)
    ( '$mark_rune'(Ch) -> Token = illegal_character(Ch)
    ; atom_codes(A, [Ch]),
      unquoted_atom_token(A, Token)
    ),
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

% read_possible_comment(Typ, Ch, Dict, Order, Tokens)
% checks to see whether / + Ch is a / + * comment or a symbol.  If the
% former, it skips the comment.  If the latter it just calls read_symbol.
%
% ('/' has been read)
read_possible_comment(4, 0'*, Dict, Order, Tokens) :- !,
    read_comment(block, Dict, Order, Tokens).
read_possible_comment(Typ, Ch, Dict, Order, [Atom|Tokens]) :-
    read_symbol(Typ, Ch, Chars, NextCh, NextTyp), % might read 0 chars
    atom_token([0'/|Chars], Atom),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

% A symbol, an atom by itself
read_tokens_punct(0, Ch, _, Dict, Order, [Atom|Tokens]) :-
    atom_codes(A, [Ch]),
    unquoted_atom_token(A, Atom),
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
% An opening bracket
read_tokens_punct(1, Ch, Close, Dict, Order, [open_bracket(Ch, Close)|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
% A closing bracket
read_tokens_punct(2, Ch, _, Dict, Order, [close_bracket(Ch)|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
% A bracket with no pair (an error)
read_tokens_punct(3, Ch, _, Dict, Order, [unpaired_bracket(Ch)|Tokens]) :-
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
% An opening quote: the text up to its closing quote, as a "..." text
% (but the closing quote is never doubled, and it does not nest)
read_tokens_punct(4, _, Close, Dict, Order, Tokens) :-
    getct(Ch, Typ),
    read_quoted(Typ, Ch, Close, Dict, Order, Tokens).
% A closing quote alone (an error)
read_tokens_punct(5, Ch, _, Dict, Order, [close_quote(Ch)|Tokens]) :-
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

read_tokens_solo(0'!, Dict, Order, [atom(!)|Tokens]) :-
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0';, Dict, Order, [atom(;)|Tokens]) :-
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'%, Dict, Order, Tokens) :-   % comment
    read_comment(line, Dict, Order, Tokens).
read_tokens_solo(0'(, Dict, Order, Tokens) :-
    getct1(NextCh, NextTyp),
    ( NextCh = 0') ->
        Tokens = [atom('()')|Tokens_],
        getct(NextCh2, NextTyp2),
        read_tokens(NextTyp2, NextCh2, Dict, Order, Tokens_)
    ;
        Tokens = ['('|Tokens_],
        read_tokens(NextTyp, NextCh, Dict, Order, Tokens_)
    ).
read_tokens_solo(0'), Dict, Order, [')'|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0',, Dict, Order, [','|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'[, Dict, Order, ['['|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'], Dict, Order, [']'|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'{, Dict, Order, ['{'|Tokens]) :-
    ( current_prolog_flag(read_curly_blocks, on) ->
        % When reading curly blocks, the tokenizer suspends
        % when '{' is found (not only after '.').  The names of the
        % block go to other dictionaries: close the order list.
        Tokens = [],
        Order = []
    ; getct1(NextCh, NextTyp),
      read_tokens(NextTyp, NextCh, Dict, Order, Tokens)
    ).
read_tokens_solo(0'|, Dict, Order, ['|'|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'}, Dict, Order, ['}'|Tokens]) :-
    getct1(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
read_tokens_solo(0'", Dict, Order, Tokens) :-  % "string"
    getct(Ch, Typ),
    read_quoted(Typ, Ch, 0'", Dict, Order, Tokens).
read_tokens_solo(0''', Dict, Order, Tokens) :- % 'atom'
    getct(Ch, Typ),
    read_quoted(Typ, Ch, 0''', Dict, Order, Tokens).

% read_name(Typ, Char, String, LastCh, LastTyp)
% reads a sequence of letters, digits, and underscores, and returns
% them as String.  The first character which cannot join this sequence
% is returned as LastCh.

read_name(1, Char, String, LastCh, LastTyp) :- !,
    read_name_(Char, String, LastCh, LastTyp).
read_name(2, Char, String, LastCh, LastTyp) :- !,
    read_name_(Char, String, LastCh, LastTyp).
read_name(3, Char, String, LastCh, LastTyp) :- !,
    read_name_(Char, String, LastCh, LastTyp).
read_name(6, Char, String, LastCh, LastTyp) :- !,
    read_name_(Char, String, LastCh, LastTyp).
read_name(LastTyp, LastCh, [], LastCh, LastTyp).

read_name_(Char, String, LastCh, LastTyp) :-
    String = [Char|Chars],
    getct(NextCh, NextTyp),
    read_name(NextTyp, NextCh, Chars, LastCh, LastTyp).

% read_symbol(Typ, Ch, String, NextCh, NextTyp)
% reads the other kind of atom which needs no quoting: one which is
% a string of "symbol" characters.

read_symbol(4, Char, String, LastCh, LastTyp) :- !,
    String = [Char|Chars],
    getct(NextCh, NextTyp),
    read_symbol(NextTyp, NextCh, Chars, LastCh, LastTyp).
read_symbol(LastTyp, LastCh, [], LastCh, LastTyp).

% read_fullstop(Typ, Char, Dict, Order, Tokens)
% looks at the next character after a full stop.  If the next character is
% an end of file, a layout character or %, this is a clause terminator, else
% this is just an ordinary symbol and we call read_symbol to process it.

read_fullstop(-1, _, _, _, [.]) :- !. % end of file
read_fullstop(0, _, _Dict, _, [.]) :- !. % END OF CLAUSE
read_fullstop(5, 0'%, _, _, Tokens) :- !,       % END OF CLAUSE
    % TODO: read doccomment?
    skip_line_comment(Tokens, [.]).          % skip newline
read_fullstop(Typ, Ch, Dict, Order, [Atom|Tokens]) :-
    read_symbol(Typ, Ch, S, NextCh, NextTyp),   % symbol
    atom_token([0'.|S], Atom),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

% read_quoted(Typ, Ch, Quote, Dict, Order, Tokens)
% reads an atom or string (delimited by Quote characters), then
% continue reading tokens.

read_quoted(Typ, Ch, Quote, Dict, Order, Tokens) :-
    read_quoted_(Typ, Ch, S, Quote, Dict, Order, S, Tokens).

read_quoted_(-1, _, [], Quote, _Dict, _, S, Tokens) :- !,
    % Not expected end_of_file in quoted atom or string
    quoted_token(Quote, S, Tokens, Tokens1),
    Tokens1 = [unexpected(-1)].
read_quoted_(5, Quote, Chars, Quote, Dict, Order, S, Tokens) :- !,
    getct(Ch, Typ),                     % closing or doubled quote
    read_quoted_end(Typ, Ch, Quote, Chars, Dict, Order, S, Tokens).
read_quoted_(4, 92, Chars, Quote, Dict, Order, S, Tokens) :-
    current_prolog_flag(character_escapes, CEF),     % escaped character
    CEF \== off,
    !,
    getct(Ch, Typ),                
    escape_error(Typ, Ch, CEF, Tokens, Tokens1),
    escape_sequence(Typ, Ch, CEF, Chars, RestChars, OtTyp, OtCh),
    read_quoted_(OtTyp, OtCh, RestChars, Quote, Dict, Order, S, Tokens1).
read_quoted_(_Typ, Char, Chars, Quote, _Dict, _, S, Tokens) :-
    % Do not allow newline if quoting an atom
    Char = 0'\n, Quote = 0''', !,
    Chars = [],
    quoted_token(Quote, S, Tokens, Tokens1),
    Tokens1 = [unexpected(Char)].
read_quoted_(7, Char, [Char|Chars], Quote, Dict, Order, S, [bidi_override(Char)|Tokens]) :-
    bidi_override(Char), !,             % allowed only as an escape
    getct(Ch, Typ),
    read_quoted_(Typ, Ch, Chars, Quote, Dict, Order, S, Tokens).
read_quoted_(_, Char, [Char|Chars], Quote, Dict, Order, S, Tokens) :-
    getct(Ch, Typ),                     % ordinary character
    read_quoted_(Typ, Ch, Chars, Quote, Dict, Order, S, Tokens).

read_quoted_end(5, Quote, Quote, [Quote|Chars], Dict, Order, S, Tokens) :-
    Quote =< 0x7F, !,
    getct(Ch, Typ),                     % doubled quote
    read_quoted_(Typ, Ch, Chars, Quote, Dict, Order, S, Tokens).
read_quoted_end(NextTyp, NextCh, Quote, [], Dict, Order, S, Tokens) :-
    quoted_token(Quote, S, Tokens, Tokens0),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens0).

quoted_token(0''', S, Tokens, Tokens0) :- !,
    atom_token(S, Token), Tokens = [Token|Tokens0].
quoted_token(0'", S, Tokens, Tokens0) :- !,
    text_token(string(S), S, Tokens, Tokens0).
quoted_token(Close, S, Tokens, Tokens0) :- % a closing quote beyond ASCII
    '$rune_punct'(Close, 5, Open),
    text_token(quoted_pair(Open, Close, S), S, Tokens, Tokens0).

% (an escape sequence may give a code that is not a character)
text_token(Token, S, Tokens, Tokens0) :-
    ( catch(string_bytes(S, _), error(representation_error(_), _), fail) ->
        Tokens = [Token|Tokens0]
    ; Tokens = [badatom(S)|Tokens0]
    ).

% An unknown escape (the backslash followed by Ch of type Typ) is an
% error with character_escapes set to iso (ISO); with sicstus, the
% backslash is dropped
escape_error(Typ, Ch, iso, [unknown_escape(Ch)|Tokens], Tokens) :-
    Ch >= 0, \+ known_escape(Typ, Ch), !.
escape_error(_, _, _, Tokens, Tokens).

known_escape(0, _).                     % continuation (any layout)
known_escape(4, 0'^).
known_escape(3, D) :- D =< 0'7.
known_escape(1, 0'x).
known_escape(1, 0'u).
known_escape(2, 0'U).
known_escape(1, 0'c).
known_escape(1, L) :- symbolic_control_char(L, _).
known_escape(_, 0'\\).                 % meta escapes
known_escape(_, 0''').
known_escape(_, 0'").
known_escape(_, 0'`).

escape_sequence(0, _, _, Chars, Chars, Typ, Ch) :- !,
    getct(Ch, Typ).                     % continuation escape sequence
escape_sequence(4, 0'^, _, [Char|Chars], Chars, NextTyp, NextCh) :- !,
    getct(Ch, Typ),                     % starts a control_escape_char
    ( control_character(Typ, Ch, CC) ->
        Char = CC,
        getct(NextCh, NextTyp)
    ; Char = 0'^,
      NextTyp = Typ,
      NextCh = Ch
    ).
escape_sequence(3, D, CEF, [Char|Chars], Chars, NextTyp, NextCh) :-
    D =< 0'7, !,                         % octal escape sequence
    getct(Ch, Typ),
    ( CEF = sicstus ->
        read_n_octal(Typ, Ch, 2, Ds, NextTyp, NextCh)
    ; read_octal_iso(Typ, Ch, Ds),
      getct(NextCh, NextTyp)
    ),
    number_codes(Char, 8, [D|Ds]).
escape_sequence(1, 0'x, CEF, [Char|Chars], Chars, NextTyp, NextCh) :- !,
    getct(Ch, Typ),                     % hexadecimal escape sequence
    ( CEF = sicstus ->
        read_n_hexa(Typ, Ch, 2, Ds, NextTyp, NextCh)
    ; read_hexa_iso(Typ, Ch, Ds),
      getct(NextCh, NextTyp)
    ),
    number_codes(Char, 16, [0'0|Ds]).
escape_sequence(1, 0'u, _, [Char|Chars], Chars, NextTyp, NextCh) :- !,
    getct(Ch, Typ),                     % Unicode escape sequence (4 digits)
    read_n_hexa(Typ, Ch, 4, Ds, NextTyp, NextCh),
    hexa_escape_code(Ds, 4, Char).
escape_sequence(2, 0'U, _, [Char|Chars], Chars, NextTyp, NextCh) :- !,
    getct(Ch, Typ),                     % Unicode escape sequence (8 digits)
    read_n_hexa(Typ, Ch, 8, Ds, NextTyp, NextCh),
    hexa_escape_code(Ds, 8, Char).
escape_sequence(1, 0'c, _, Chars, Chars, NextTyp, NextCh) :- !,
    getct1(NextCh, NextTyp).              % skip layout
escape_sequence(1, L, _, [Char|Chars], Chars, NextTyp, NextCh) :-
    symbolic_control_char(L, Char), !,   % control escape sequence
    getct(NextCh, NextTyp).
escape_sequence(_, Ch, _, [Ch|Chars], Chars, NextTyp, NextCh) :-
    getct(NextCh, NextTyp).

control_character(4, 0'?, 127).
control_character(4, 0'@, 0).
control_character(2, C, CC) :-    % This includes also "_"
    CC is C mod 32.
control_character(1, C, CC) :-
    CC is C mod 32.
control_character(4, C, CC) :-
    C >= 0'[, C =< 0'^,
    CC is C mod 32.

symbolic_control_char(0'a, 7).
symbolic_control_char(0'b, 8).
symbolic_control_char(0't, 9).
symbolic_control_char(0'n,10).
symbolic_control_char(0'v,11).
symbolic_control_char(0'f,12).
symbolic_control_char(0'r,13).
symbolic_control_char(0'e,27).
symbolic_control_char(0's,32).
symbolic_control_char(0'd,127).

% Read at most N octal digits
read_n_octal(3, D, N, [D|Ds], EndTyp, EndCh) :-
    N >= 1, D =< 0'7, !,
    getct(Ch, Typ),
    N1 is N - 1,
    read_n_octal(Typ, Ch, N1, Ds, EndTyp, EndCh).
read_n_octal(EndTyp, EndCh, _, [], EndTyp, EndCh).

% Read at most N hexadecimal digits
read_n_hexa(TD, D, N, [D|Ds], EndTyp, EndCh) :-
    N >= 1, hexa_digit(TD, D), !,
    getct(Ch, Typ),
    N1 is N - 1,
    read_n_hexa(Typ, Ch, N1, Ds, EndTyp, EndCh).
read_n_hexa(EndTyp, EndCh, _, [], EndTyp, EndCh).

% The code of \uXXXX or \UXXXXXXXX, with exactly N hexadecimal digits
% (PIP 0112, 4.5); with fewer, -1 (not a character: an error)
hexa_escape_code(Ds, N, Char) :-
    ( length(Ds, N) -> number_codes(Char, 16, [0'0|Ds])
    ; Char = -1
    ).

read_octal_iso(4, 92, []) :- !.  % ends in \
read_octal_iso(3, D, [D|Ds]) :-
    D =< 0'7, !,
    getct(Ch, Typ),
    read_octal_iso(Typ, Ch, Ds).
read_octal_iso(_, _, Ds) :- % ignore other characters % TODO: error instead?
    getct(Ch, Typ),
    read_octal_iso(Typ, Ch, Ds).

read_hexa_iso(4, 92, []) :- !.  % ends in \
read_hexa_iso(TD, D, [D|Ds]) :-
    hexa_digit(TD, D), !,
    getct(Ch, Typ),
    read_hexa_iso(Typ, Ch, Ds).
read_hexa_iso(_, _, Ds) :- % ignore other characters % TODO: error instead?
    getct(Ch, Typ),
    read_hexa_iso(Typ, Ch, Ds).

hexa_digit(3, _).
hexa_digit(2, D) :- D =< 0'F.
hexa_digit(1, D) :- D =< 0'f.

% read_number reads an unsigned integer or float. This is the most difficult
% part of the tokenizer. There are seven forms of number:
%   <digits>                                    integer in decimal
%   <base> ' <base-digits>                      integer in other base (2..36)
%   <digits> . <digits>                         float
%   <digits> . <digits> (e|E) (-|+| ) <digits>  float with exponent
%   0.Nan                                       Not-a-number value
%   0.Inf                                       Infinite
%   0 ' <character>                             ascii code of the character
%   0 b <bin-digits>                            binary integer
%   0 o <oct-digits>                            octal integer
%   0 x <hex-digits>                            hexadecimal integer
%

read_number(0'0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_0(Typ, Ch, N, Dict, Order, Tokens).
read_number(D, N, Dict, Order, Tokens) :-
    getct(Ch, Typ),
    read_digits(Typ, Ch, S, [D|S], N, Dict, Order, Tokens).

read_after_0(3, D, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_digits(Typ, Ch, S, [D|S], N, Dict, Order, Tokens).
read_after_0(4, 0'., N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_period(Typ, Ch, S, [0'0|S], N, Dict, Order, Tokens).
read_after_0(1, 0'b, N, Dict, Order, Tokens) :- !,
    read_based_int(2, S, EndTyp, EndCh),
    based_int_or_atom(S, 2, 0'b, N, EndTyp, EndCh, Dict, Order, Tokens).
read_after_0(1, 0'o, N, Dict, Order, Tokens) :- !,
    read_based_int(8, S, EndTyp, EndCh),
    based_int_or_atom(S, 8, 0'o, N, EndTyp, EndCh, Dict, Order, Tokens).
read_after_0(1, 0'x, N, Dict, Order, Tokens) :- !,
    read_based_int(16, S, EndTyp, EndCh),
    based_int_or_atom(S, 16, 0'x, N, EndTyp, EndCh, Dict, Order, Tokens).
read_after_0(5, 0''', N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_quoted_character(Typ, Ch, N, Dict, Order, Tokens).
read_after_0(Typ, Ch, 0, Dict, Order, Tokens) :-
    read_tokens(Typ, Ch, Dict, Order, Tokens).

read_digits(3, D, [D|S], S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_digits(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_digits(4, 0'., S, S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_period(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_digits(5, 0''', [], S0, N, Dict, Order, Tokens) :-
    number_codes(Base, 10, S0),
    Base >= 2,
    Base =< 36, !,
    read_based_int(Base, S1, EndTyp, EndCh),
    based_int_or_quoted(S1, Base, N, EndTyp, EndCh, Dict, Order, Tokens).
read_digits(Typ, Ch, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    read_tokens(Typ, Ch, Dict, Order, Tokens).

read_after_period(3, D, [0'.,D|S], S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_after_period(2, 0'N, [], "0", Nan, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_inf_or_nan(Ch, Typ, 0'N, Nan, Dict, Order, Tokens).
read_after_period(2, 0'I, [], "0", Inf, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_inf_or_nan(Ch, Typ, 0'I, Inf, Dict, Order, Tokens).
read_after_period(Typ, Ch, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    read_fullstop(Typ, Ch, Dict, Order, Tokens).

read_after_float(3, D, [D|S], S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_after_float(1, 0'e, S, S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float_e(Typ, Ch, 0'e, S, S0, N, Dict, Order, Tokens).
read_after_float(2, 0'E, S, S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float_e(Typ, Ch, 0'E, S, S0, N, Dict, Order, Tokens).
read_after_float(Typ, Ch, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    read_tokens(Typ, Ch, Dict, Order, Tokens).

read_after_float_e(3, D, E, [E,D|S], S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_exp(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_after_float_e(4, 0'+, E, S, S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float_e_sign(Typ, Ch, E, 0'+, S, S0, N, Dict, Order, Tokens).
read_after_float_e(4, 0'-, E, S, S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_float_e_sign(Typ, Ch, E, 0'-, S, S0, N, Dict, Order, Tokens).
read_after_float_e(Typ, Ch, E, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    token_start_e(E, Typ, Ch, Dict, Order, Tokens).

read_after_float_e_sign(3, D, E, Sign, [E,Sign,D|S], S0, N, Dict, Order, Tokens):-!,
    getct(Ch, Typ),
    read_after_exp(Typ, Ch, S, S0, N, Dict, Order, Tokens). 
read_after_float_e_sign(Typ, Ch, E, Sign, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    token_start_e_sign(E, Sign, Typ, Ch, Dict, Order, Tokens).

read_after_exp(3, D, [D|S], S0, N, Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_after_exp(Typ, Ch, S, S0, N, Dict, Order, Tokens).
read_after_exp(Typ, Ch, [], S0, N, Dict, Order, Tokens) :-
    number_codes(N, 10, S0),
    read_tokens(Typ, Ch, Dict, Order, Tokens).

token_start_e(0'e, Typ, Ch, Dict, Order, [Atom|Tokens]) :-
    read_name(Typ, Ch, S0, NextCh, NextTyp),
    atom_token([0'e|S0], Atom),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
token_start_e(0'E, Typ, Ch, Dict, Order, [var(Var,S)|Tokens]) :-
    S = [0'E|S0],
    read_name(Typ, Ch, S0, NextCh, NextTyp),
    var_node(Dict, S, Var, Order, Order1),
    read_tokens(NextTyp, NextCh, Dict, Order1, Tokens).

token_start_e_sign(0'e, Sign, Typ, Ch, Dict, Order, [atom(e)|Tokens]) :-
    token_start_sign(Sign, Typ, Ch, Dict, Order, Tokens).
token_start_e_sign(0'E, Sign, Typ, Ch, Dict, Order, [var(Var,[0'E])|Tokens]) :-
    var_node(Dict, [0'E], Var, Order, Order1),
    token_start_sign(Sign, Typ, Ch, Dict, Order1, Tokens).

token_start_sign(Sign, Typ, Ch, Dict, Order, [Atom|Tokens]) :- 
    read_symbol(Typ, Ch, Chars, NextCh, NextTyp),
    atom_token([Sign|Chars], Atom),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

% Maybe read 0.Inf or 0.Nan ('0'+'.'+Char0 has been read)
read_inf_or_nan(Ch, Typ, Char0, Num, Dict, Order, Tokens) :- !,
    S = [Char0|S0],
    read_name(Typ, Ch, S0, NextCh, NextTyp),
    ( S = "Nan" ->
        number_codes(Num,10,"0.Nan"), % Num is 0/0
        Tokens = Tokens0, Order1 = Order
    ; S = "Inf" ->
        number_codes(Num,10,"0.Inf"), % Num is 1/0
        Tokens = Tokens0, Order1 = Order
    ; % none, read as a 0+'.'+variable
      Num = 0,
      var_node(Dict, S, Var, Order, Order1),
      Tokens = [atom(.),var(Var,S)|Tokens0]
    ),
    read_tokens(NextTyp, NextCh, Dict, Order1, Tokens0).

read_based_int(Base, S, EndTyp, EndCh) :-
    MaxDigit is 0'0+Base-1,
    MaxLetter is 0'A+Base-11,
    getct(Ch, Typ),
    read_based_int_digits(Typ, Ch, MaxDigit, MaxLetter, S, EndTyp, EndCh).

read_based_int_digits(3, D, MaxDigit, MaxLetter, [D|Ds], EndTyp, EndCh) :-
    D =< MaxDigit, !,
    getct(Ch, Typ),
    read_based_int_digits(Typ, Ch, MaxDigit, MaxLetter, Ds, EndTyp, EndCh).
read_based_int_digits(2, D, MaxDigit, MaxLetter, [D|Ds], EndTyp, EndCh) :-
    D =< MaxLetter, !,
    getct(Ch, Typ),
    read_based_int_digits(Typ, Ch, MaxDigit, MaxLetter, Ds, EndTyp, EndCh).
read_based_int_digits(1, D, MaxDigit, MaxLetter, [D|Ds], EndTyp, EndCh) :-
    D =< MaxLetter+0'a-0'A, !,
    getct(Ch, Typ),
    read_based_int_digits(Typ, Ch, MaxDigit, MaxLetter, Ds, EndTyp, EndCh).
read_based_int_digits(Typ, Ch, _, _, [], Typ, Ch).

based_int_or_atom([], _, L, 0, Typ, Ch, Dict, Order, [Atom|Tokens]) :- !,
    read_name(Typ, Ch, S0, NextCh, NextTyp),    % not based int, start of
    atom_token([L|S0], Atom),                   % atom with letter L      
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).
based_int_or_atom(S, Base, _, N, Typ, Ch, Dict, Order, Tokens) :-
    number_codes(N, Base, S),
    read_tokens(Typ, Ch, Dict, Order, Tokens).

based_int_or_quoted([], Base, Base, Typ, Ch, Dict, Order, Tokens) :- !,
    % not based int, start of quoted atom
    read_quoted(Typ, Ch, 0''', Dict, Order, Tokens).
based_int_or_quoted(S, Base, N, Typ, Ch, Dict, Order, Tokens) :-
    number_codes(N, Base, S),
    read_tokens(Typ, Ch, Dict, Order, Tokens).

read_quoted_character(4, 92, N, Dict, Order, Tokens) :- % backslash
    current_prolog_flag(character_escapes, CEF),
    CEF \== off,
    !,
    getct(Ch, Typ),
    escape_error(Typ, Ch, CEF, Tokens, Tokens1),
    escape_sequence(Typ, Ch, CEF, Chars, [], OtTyp, OtCh),
    continue_quoted_character(Chars, N, OtTyp, OtCh, Dict, Order, Tokens1).
read_quoted_character(5, 0''', 0''', Dict, Order, Tokens) :-
    current_prolog_flag(character_escapes, iso),
    !,
    getct(Ch, Typ),
    read_another_quote(Typ, Ch, Dict, Order, Tokens).
read_quoted_character(_, N, N, Dict, Order, Tokens) :-
    getct(NextCh, NextTyp),
    read_tokens(NextTyp, NextCh, Dict, Order, Tokens).

continue_quoted_character([], N, Typ, Ch, Dict, Order, Tokens) :- !, % was null
    read_quoted_character(Typ, Ch, N, Dict, Order, Tokens).
continue_quoted_character([N], N, Typ, Ch, Dict, Order, Tokens) :-
    % (an escape sequence may give a code that is not a character: an
    % error token after the number)
    ( scalar_value(N) -> Tokens = Tokens1
    ; Tokens = [badatom([N])|Tokens1]
    ),
    read_tokens(Typ, Ch, Dict, Order, Tokens1).

% A Unicode scalar value (not a surrogate)
scalar_value(C) :-
    C >= 0, C =< 0x10FFFF, \+ (C >= 0xD800, C =< 0xDFFF).

read_another_quote(5, 0''', Dict, Order, Tokens) :- !,
    getct(Ch, Typ),
    read_tokens(Typ, Ch, Dict, Order, Tokens).
read_another_quote(Typ, Ch, Dict, Order, Tokens) :- % Accept also only a "'"
    read_tokens(Typ, Ch, Dict, Order, Tokens).

% The variable Var of the name S, in the dictionary Dict.  Order is the
% open end of the list of names in the order of their first occurrence
% (see read_tokens/3), Order1 its new end.  Node is [Var|Sing], Sing
% unbound while the name is a singleton.
var_node(Dict, S, Var, Order, Order1) :-
    dic_lookup(Dict, S, Node),
    ( var(Node) ->
        Node = [Var|_], Order = [S-Node|Order1]
    ; Node = [Var|[]], % The [] marks it is not singleton
      Order1 = Order
    ).

% TODO: speedup - use some internal atom_codes/2 that fail
atom_token(String, atom(Atom)) :-
    % atom_codes/2 may throw an exception if:
    %  - it tries to produce a very long atom and dynamic atom size
    %    is deactivated (the following assumes dynamic atom size is
    %    activated).
    %  - escaped sequence in the atom produces non valid character_code
    catch(atom_codes(Atom, String),
          error(representation_error(character_code), _),
          fail), !.
atom_token(String, badatom(String)).

% The token of an unquoted atom A beyond ASCII: an error with the flag
% unicode_atoms set to reject (PIP 0112, 4.11)
unquoted_atom_token(A, Token) :-
    ( current_prolog_flag(unicode_atoms, reject) -> Token = non_ascii_atom(A)
    ; Token = atom(A)
    ).

% ===========================================================================
% Parsing comments

valid_doccomment_mark(Ch) :-
    current_prolog_flag(doccomments, Enabled), % doccomments allowed
    Enabled == on,
    doccomment_mark(Ch).

% Marks for doccomments. Those appear as the next character after a
% '%...'  or '/*...*/' comment.
doccomment_mark(0'!).
doccomment_mark(0'<).

% ('%' or '/'+'*' has been read)
read_comment(Style, Dict, Order, Tokens) :-
    getct(NextCh, NextTyp),
    ( valid_doccomment_mark(NextCh) -> % doccomment found
        read_doccomment(Style, NextCh, DocToken, Cont),
        doccomment_tokens(DocToken, Tokens, Tokens0)
    ; skip_comment(Style, NextTyp, NextCh, Cont, Tokens, Tokens0)
    ),
    read_comment_cont(Cont, Dict, Order, Tokens0).

% Continue reading comments
read_comment_cont(Cont, Dict, Order, Tokens) :-
    ( Cont = cont_after_layout(Typ, Ch) -> % after_layout
        read_tokens_after_layout(Typ, Ch, Dict, Order, Tokens)
    ; Cont = cont_after_layout0 -> % read next and after_layout 
        getct1(Ch, Typ),
        read_tokens_after_layout(Typ, Ch, Dict, Order, Tokens)
    ; Cont = cont_eof_comment ->
        Tokens = ['/* ...']
    ; Cont = cont_doccomment(MarkCh), % another doccomment
      read_doccomment(line, MarkCh, DocToken, Cont0),
      doccomment_tokens(DocToken, Tokens, Tokens0),
      read_comment_cont(Cont0, Dict, Order, Tokens0)
    ).

% The doccomment token, after an error token if its text has a
% bidirectional override
doccomment_tokens(DocToken, Tokens, Tokens0) :-
    DocToken = doccomment(_, _, Chars),
    ( bidi_in(Chars, C) ->
        Tokens = [bidi_override(C), DocToken|Tokens0]
    ; Tokens = [DocToken|Tokens0]
    ).

% ---------------------------------------------------------------------------
% Skip a non-documenting comment

% Skip the comment; Tokens is Tokens0 after an error token for each
% bidirectional override in it
% ('%'+NextCh has just been read)
skip_comment(line, NextTyp, NextCh, Cont, Tokens, Tokens0) :-
    ( ( line_end(NextCh) % no more chars in the line
      ; NextTyp = -1 % no more chars in the file
      ) ->
        Tokens = Tokens0,
        Cont = cont_after_layout(NextTyp, NextCh)
    ; bidi_override(NextCh) ->
        Tokens = [bidi_override(NextCh)|Tokens1],
        skip_line_comment(Tokens1, Tokens0),
        Cont = cont_after_layout0
    ; skip_line_comment(Tokens, Tokens0),
      Cont = cont_after_layout0
    ).
% ('/'+'*'+NextCh has just been read)
skip_comment(block, NextTyp, NextCh, Cont, Tokens, Tokens0) :-
    ( NextTyp = -1 -> % end of file
        Tokens = Tokens0,
        Cont = cont_eof_comment
    ; NextTyp = 4, NextCh = 0'* -> % another asterisk
        skip_comment_asterisk(Cont, Tokens, Tokens0)
    ; bidi_override(NextCh) ->
        Tokens = [bidi_override(NextCh)|Tokens1],
        skip_comment_block(Cont, Tokens1, Tokens0)
    ; skip_comment_block(Cont, Tokens, Tokens0)
    ).

% Skip the rest of a line comment
skip_line_comment(Tokens, Tokens0) :-
    '$skip_comment'(0, Stop),
    ( bidi_override(Stop) ->
        Tokens = [bidi_override(Stop)|Tokens1],
        skip_line_comment(Tokens1, Tokens0)
    ; Tokens = Tokens0
    ).

% Skip codes until '*' is found
% ('/'+'*'+... has been read)
skip_comment_block(Cont, Tokens, Tokens0) :-
    '$skip_comment'(1, Stop),
    ( Stop = 0'* ->
        skip_comment_asterisk(Cont, Tokens, Tokens0)
    ; Stop = -1 -> % end of file during comment
        Tokens = Tokens0,
        Cont = cont_eof_comment
    ; % a bidirectional override
      Tokens = [bidi_override(Stop)|Tokens1],
      skip_comment_block(Cont, Tokens1, Tokens0)
    ).

% '*' was found inside a '/'+'*'+... comment, continue read
skip_comment_asterisk(Cont, Tokens, Tokens0) :-
    getct(Ch, Typ),
    skip_comment_asterisk_(Typ, Ch, Cont, Tokens, Tokens0).

skip_comment_asterisk_(4, 0'/, Cont, Tokens, Tokens0) :- !, % */ found
    Tokens = Tokens0,
    Cont = cont_after_layout0.
skip_comment_asterisk_(4, 0'*, Cont, Tokens, Tokens0) :- !, % '**' found, continue read
    skip_comment_asterisk(Cont, Tokens, Tokens0).
skip_comment_asterisk_(_, Ch, Cont, Tokens, Tokens0) :- % neither '**' nor '*/' found
    ( bidi_override(Ch) ->
        Tokens = [bidi_override(Ch)|Tokens1]
    ; Tokens = Tokens1
    ),
    skip_comment_block(Cont, Tokens1, Tokens0).

% A line terminator (PIP 0112, 4.4.1): LF, VT, FF, CR, NEL, LS, PS
line_end(C) :- C >= 0'\n, C =< 0'\r, !.
line_end(0x85).
line_end(0x2028).
line_end(0x2029).

% (in doccomments a CR is text, as in a CR LF the LF ends the line)
doc_line_end(C) :- line_end(C), C =\= 0'\r.

bidi_in([C0|Cs], C) :-
    ( bidi_override(C0) -> C = C0 ; bidi_in(Cs, C) ).

% A bidirectional override or isolate (U+202A..202E, U+2066..2069),
% rejected outside escapes (PIP 0112, 4.4.3: Trojan Source)
bidi_override(C) :- C >= 0x202A, C =< 0x202E, !.
bidi_override(C) :- C >= 0x2066, C =< 0x2069.

% ---------------------------------------------------------------------------

% Read a documenting comment (doccomment)
read_doccomment(Style, MarkCh, DocToken, Cont) :-
    current_input(InStream),
    line_position(InStream, Col),
    get_doccomment_token(Style, Col, MarkCh, Chars, DocToken),
    getct(NextCh1, NextTyp1),
    read_doccomment_(NextTyp1, NextCh1, Style, Chars, Cont).

% In '%' comments, a space is added to the first line to help in
% processing of layout-sensitive code.
% TODO: We assume that all the '%' lines following '%!' comments are
%       aligned.
get_doccomment_token(line, Col, MarkCh, Chars, DocToken) :-
    Col2 is Col - 1,
    DocToken = doccomment(Col2, MarkCh, " "||Chars).
% In '/*...*/' comments, we add blanks until we reach the column
% number. That effectively aligns the first with the rest of the
% columns (to help in processing of layout-sensitive code).
get_doccomment_token(block, Col, MarkCh, Chars, DocToken) :-
    n_blanks(Col, Chars2, Chars),
    DocToken = doccomment(0, MarkCh, Chars2).

% Reads the contents of a doccomment
read_doccomment_(-1, _, line, Chars, Cont) :- !, % end of file
    Chars = [],
    Cont = cont_after_layout(-1, -1).
read_doccomment_(-1, _, _, Chars, Cont) :- !, % end of file
    Chars = [],
    Cont = cont_eof_comment.
read_doccomment_(_, 0'*, block, Chars, Cont) :- !, % '*'
    getct(Ch, Typ),
    read_doccomment_asterisk(Typ, Ch, Chars, Cont).
read_doccomment_(_, C, line, Chars, Cont) :- doc_line_end(C), !, % new line
    getct(Ch, Typ),
    Chars = [0'\n|Chars0],
    read_doccomment_nl(Typ, Ch, Chars0, Cont).
read_doccomment_(_, Char, Style, [Char|Chars], Cont) :-
    getct(Ch, Typ),                     % ordinary character
    read_doccomment_(Typ, Ch, Style, Chars, Cont).

% Continue reading the next (maybe) doccomment line after a new line.
read_doccomment_nl(0, C, Chars, Cont) :-
    \+ doc_line_end(C), % skip blanks except newlines
    !,
    getct(Ch, Typ),
    read_doccomment_nl(Typ, Ch, Chars, Cont).
read_doccomment_nl(_, 0'%, Chars, Cont) :- !,
    getct(Ch, Typ),
    ( valid_doccomment_mark(Ch) -> % another doccomment found
        Chars = [],
        Cont = cont_doccomment(Ch)
    ; % continue in the same doccomment
      read_doccomment_(Typ, Ch, line, Chars, Cont)
    ).
read_doccomment_nl(NextTyp, NextCh, Chars, Cont) :-
    Chars = [],
    Cont = cont_after_layout(NextTyp, NextCh).

% '*' inside a doccomment block has been read
read_doccomment_asterisk(_, NextCh0, Chars, Cont) :- NextCh0 = 0'/, !,
    Chars = [], 
    Cont = cont_after_layout0.
read_doccomment_asterisk(_, NextCh0, Chars, Cont) :-
    Chars = [0'*, NextCh0|Chars0],
    getct(Ch, Typ),
    read_doccomment_(Typ, Ch, block, Chars0, Cont).

n_blanks(I, Cs, Cs0) :- I =< 0, !, Cs = Cs0.
n_blanks(I, [0' |Cs], Cs0) :- I1 is I - 1, n_blanks(I1, Cs, Cs0).

