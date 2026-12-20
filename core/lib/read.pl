:- module(read, [
    read/1, read/2, read_term/2, read_term/3,
    read_top_level/3, second_prompt/2, read_option/1
   ], [assertions, nortchecks, isomodes, define_flag, datafacts]).

:- doc(title,"Term input").  

:- doc(module,"This module provides facilities for reading terms in
   Prolog syntax.  This is very convenient in many cases (and not only
   if you are writing a Prolog compiler) because Prolog terms are easy
   to write and can encode a large amount of information in a
   human-readable fashion. Note that, in addition, the use of
   @concept{operator definitions} makes it possible to enhance the
   readibility of such terms, or, for example, data files composed of
   Prolog terms. 

   The behavior of these reading predicates can be modified in two ways: 

   @begin{itemize} 

   @item The operators that are active at run time when the reading
          predicate is called (see @ref{Defining operators}).

   @item A number of flags (see below) which control how some special
         terms are read in or activate some syntax extensions.

   @end{itemize}
").

/*  Adapted from shared code written by D.H.D.Warren + Richard O'Keefe; */
/*  all changes                                                         */
/*  Copyright (C) 1997-2002 UPM-CLIP. */

:- doc(author, "Daniel Cabeza (modifications and documentation,"||
           " adapted from SICStus 0.6 code)").
:- doc(author, "Manuel Carro (modifications and documentation)").
:- doc(author, "Jose F. Morales (modifications for curly blocks,"||
           "postfix blocks, infix dot, string constants, and doccomments)").
:- doc(author, "Manuel Hermenegildo (minor in documentation)").

:- use_module(engine(runtime_control), [current_prolog_flag/2, set_prolog_flag/2]).
:- use_module(engine(stream_basic)).
:- use_module(library(tokenize)).
:- use_module(library(dict)).
:- use_module(library(operators)).
:- use_module(library(lists), [dlist/3, length/2, append/3]).
:- use_module(library(sort), [keysort/2]).

% TODO: Can this reader be implemented deterministically?
%   The reader can do backtracking at some points:
%     - when an operator can be infix and postfix at the same time
%       (e.g. op(400, xfy, a). op(400, yf, a). X = a a. )
%   This problem is inherited by many Prologs.
% (jfran)

:- set_prolog_flag(multi_arity_warnings, off).

:- doc(define_flag/3,"The folowing flags are defined:
    @includedef{define_flag/3}
    (See @ref{Runtime system control and flags}).

    @begin{description} 

    @item{@flag{read_hiord}}

    If flag is @tt{on} (it is @tt{off} by default), a variable
    followed by a parenthesized list of arguments is read as a
    @pred{call/N} term, except if the variable is anonymous, in
    which case it is read as an anonymous predicate abstraction
    head. For example, @tt{P(X)} is read as @tt{call(P,X)} and
    @tt{_(X,Y)} as @tt{''(X,Y)}.

    @item{@flag{read_curly_blocks}} When enabled, read terms of the form
    '@tt{@{} @em{<list of sentences>} @tt{@}}'.

    @item{@flag{read_postfix_blocks}} When enabled, allow '@em{<term>
    <term>}' as valid terms.

    @item{@flag{double_quotes}} (ISO) Controls how a double-quoted
    @tt{\"...\"} string token is read: @tt{codes} (the default) reads it
    as a list of character codes, @tt{chars} as a list of one-char atoms,
    @tt{atom} as an atom, and @tt{string} (not in ISO, experimental) as
    a Ciao string term '@tt{\\\\6\\\\string}'.

    @item{@flag{read_string_data_type}} (Deprecated; prefer
    @tt{double_quotes=string}.) When enabled, strings are read
    as '@tt{\\\\6\\\\string}' terms (not as lists). Equivalent to setting
    @flag{double_quotes} to @tt{string}.

    @item{@flag{read_infix_dot}} When enabled, infix dot '@tt{.}' is read as
    '@tt{\\\\6\\\\dot}' terms (not as a list).

    @end{description}
    ").
   

define_flag(read_hiord, [on,off], off).

% When enabled, read "{ <list of sentences> }" terms
define_flag(read_curly_blocks, [on,off], off).

% When enabled, allow "term term" as valid terms
define_flag(read_postfix_blocks, [on,off], off).

% When enabled, strings are read as '\6\string' terms (not as lists).
% Deprecated: prefer the ISO double_quotes flag (read_string_data_type=on
% behaves like double_quotes=string).
define_flag(read_string_data_type, [on,off], off).

% ISO double_quotes flag: how a "..." string token is read.
%   codes  -> list of character codes (default; traditional Ciao behavior)
%   chars  -> list of one-char atoms
%   atom   -> an atom
%   string -> Ciao string term '\6\string'(Codes) (see read_string_data_type)
define_flag(double_quotes, [codes, chars, atom, string], codes).

% When enabled, infix dot '.' is read as '\6\dot' terms (not as a list)
define_flag(read_infix_dot, [on,off], off).

:- doc(read(Term), "Like @tt{read(Stream,Term)} with @var{Stream}
    associated to the current input stream.").

:- pred read(?term) + iso.

read(X) :-
    current_input(Stream),
    read_internal(X, Stream, Stream, _, _, _, read/1).

:- pred read(+Stream,?Term): stream * term + iso
# "The next term, delimited by a full-stop (i.e., a @tt{.} followed by
   either a space or a control character), is read from @var{Stream}
   and is unified with @var{Term}. The syntax of the term must agree
   with current operator declarations. If the end of @var{Stream} has
   been reached, @var{Term} is unified with the term @tt{end_of_file}.
   Further calls to @tt{read/2} for the same stream will then cause an
   error, unless the stream is connected to the terminal (in which case
   a prompt is opened on the terminal).".


read(Stream, X) :-
    current_input(CurIn),
    read_internal(X, Stream, CurIn, _, _, _, read/2).

:- pred read_term(+Stream,?Term,+Options) : 
    stream * term * list(read_option) + iso # 
"Reads a @var{Term} from @var{Stream} with the ISO-Prolog
@var{Options}.  These options can control the behavior of read term (see @pred{read_option/1}).".

read_term(Stream, X, Options) :-
    read_term_aux(Options, Stream, 3, X).


:- pred read_term(?Term,+Options) : term * list(read_option) + iso
# "Like @pred{read_term/3}, but reading from the @concept{current input}".

read_term(X, Options) :-
    current_input(Stream),
    read_term_aux(Options, Stream, 2, X).

read_term_aux(Options, Stream, N, X) :-
    option_list(Options, Vs, Ns, Ss, Lns, VarDict, N),
    current_input(CurIn),
    last_unicode_atoms(Options, default, UA),
    read_internal_ua(UA, X, Stream, CurIn, VarDict, Tokens, Lns, read_term/N),
    extract_vars(Vs, Ns, Ss, Tokens, VarDict).

% The value of the last option unicode_atoms/1 (if any)
last_unicode_atoms([], UA, UA).
last_unicode_atoms([O|Os], UA0, UA) :-
    ( O = unicode_atoms(UA1) -> true ; UA1 = UA0 ),
    last_unicode_atoms(Os, UA1, UA).

% read_internal/7 with the flag unicode_atoms set to UA (unless default)
read_internal_ua(default, X, Stream, CurIn, VarDict, Tokens, Lns, Pred) :- !,
    read_internal(X, Stream, CurIn, VarDict, Tokens, Lns, Pred).
read_internal_ua(UA, X, Stream, CurIn, VarDict, Tokens, Lns, Pred) :-
    current_prolog_flag(unicode_atoms, UA0),
    set_prolog_flag(unicode_atoms, UA),
    ( catch(read_internal(X, Stream, CurIn, VarDict, Tokens, Lns, Pred), E,
            (set_prolog_flag(unicode_atoms, UA0), throw(E))) ->
        set_prolog_flag(unicode_atoms, UA0)
    ; set_prolog_flag(unicode_atoms, UA0),
      fail
    ).

:- doc(read_top_level(Stream,Data,Variables),
    "Predicate used to read in the Top Level.").

read_top_level(Stream, Data, Variables) :-
    current_input(CurIn),
    read_internal(Data, Stream, CurIn, Variables, _, _, read_top_level/3).

option_list(V, _, _, _, _, _, Arg) :- var(V), !,
    throw(error(instantiation_error,read_term/Arg-Arg)).
option_list([], _, _, _, _, _, _) :- !.
option_list([O|Os], Vs, Ns, Ss, Ls, Dict, Arg) :- !,
    option(O, Vs, Ns, Ss, Ls, Dict, Arg),
    option_list(Os, Vs, Ns, Ss, Ls, Dict, Arg).
option_list(Os, _, _, _, _, _, Arg) :-
    throw(error(type_error(list,Os),read_term/Arg-Arg)).


:- doc(doinclude, read_option/1).

:- prop read_option(Option) + regtype
   # "@var{Option} is an allowed @pred{read_term/[2,3]} option. These
   options are: @includedef{read_option/1} They can be used to return
   the singleton variables in the term, a list of variables, etc.".

read_option(variables(_V)).
read_option(variable_names(_N)).
read_option(singletons(_S)).
read_option(lines(_StartLine, _EndLine)).
read_option(dictionary(_Dict)).
read_option(unicode_atoms(Mode)) :- unicode_atoms_mode(Mode).

% What read_term/2,3 does with an unquoted atom beyond ASCII (as the
% flag unicode_atoms; PIP 0112, 4.11): accept it, or reject it (a syntax
% error)
unicode_atoms_mode(accept).
unicode_atoms_mode(reject).

option(V, _, _, _, _, _, Arg) :- var(V), !,
    throw(error(instantiation_error,read_term/Arg-Arg)).
option(variables(Vs), variables(Vs), _, _, _, _, _) :- !.
option(variable_names(Ns), _, variable_names(Ns), _, _, _, _) :- !.
option(singletons(Ss), _, _, singletons(Ss), _, _, _) :- !.
option(lines(L0,L1), _, _, _, lines(L0,L1), _, _) :- !.
option(dictionary(Dict), _, _, _, _, Dict, _) :- !.
option(unicode_atoms(M), _, _, _, _, _, _) :- nonvar(M), unicode_atoms_mode(M), !.
option(Op, _, _, _, _, _, Arg) :-
    throw(error(domain_error(read_option,Op),read_term/Arg-Arg)).

% The options variables/1 (Vs), variable_names/1 (Ns) and singletons/1
% (Ss), in the order of the first occurrence of each variable in the
% tokens (ISO).  The names come from the variable dictionary.  Costs as
% sorting the variable tokens.
extract_vars(Vs, Ns, Ss, _, _) :- var(Vs), var(Ns), var(Ss), !. % not asked
extract_vars(Vs, Ns, Ss, Tokens, VarDict) :-
    var_tokens(Tokens, 0, VPs0),
    keysort(VPs0, VPs1),
    first_positions(VPs1, VPs), % (Var-Pos, sorted by variable)
    ( var(Vs) -> true
    ; flip_pairs(VPs, PVs0),
      keysort(PVs0, PVs),
      pairs_values(PVs, Vs1),
      Vs = variables(Vs1)
    ),
    ( var(Ns), var(Ss) -> true
    ; dic_names(VarDict, VNs0, []),
      keysort(VNs0, VNs),
      name_positions(VNs, VPs, PNs0),
      keysort(PNs0, PNs),
      pairs_values(PNs, Names),
      names_singletons(Names, Ns1, Ss1),
      Ns = variable_names(Ns1),
      Ss = singletons(Ss1)
    ).

% Var-Pos for each variable token, Pos its position
var_tokens([], _, []).
var_tokens([T|Ts], I, VPs) :-
    ( T = var(V,_) ->
        VPs = [V-I|VPs1], I1 is I+1
    ; VPs = VPs1, I1 = I
    ),
    var_tokens(Ts, I1, VPs1).

% The first pair of each variable (pairs sorted by variable, stable)
first_positions([], []).
first_positions([V-I|VPs], [V-I|VPs1]) :-
    skip_var(VPs, V, VPs2),
    first_positions(VPs2, VPs1).

skip_var([V1-_|VPs], V, VPs1) :- V1 == V, !,
    skip_var(VPs, V, VPs1).
skip_var(VPs, _, VPs).

flip_pairs([], []).
flip_pairs([K-V|KVs], [V-K|VKs]) :- flip_pairs(KVs, VKs).

pairs_values([], []).
pairs_values([_-V|KVs], [V|Vs]) :- pairs_values(KVs, Vs).

% Var-n(Name=Var, Single) for each variable in the dictionary
dic_names(D, VNs, VNs) :- var(D), !.
dic_names(dic(Str,[Var|Sing],L,R), VNs, VNs0) :-
    dic_names(L, VNs, [Var-n(Name=Var,Single)|VNs1]),
    name(Name, Str),
    ( var(Sing) -> Single = true ; Single = false ),
    dic_names(R, VNs1, VNs0).

% Pos-N for each Var-N, with the position of Var in VPs (both sorted by
% variable); '$none' (after the numbers) if Var is not in the tokens
name_positions([], _, []).
name_positions([V-N|VNs], VPs, [P-N|PNs]) :-
    var_position(VPs, V, P, VPs1),
    name_positions(VNs, VPs1, PNs).

var_position([], _, '$none', []).
var_position([V1-I|VPs], V, P, VPs1) :-
    compare(O, V1, V),
    ( O = (<) -> var_position(VPs, V, P, VPs1)
    ; O = (=) -> P = I, VPs1 = VPs
    ; P = '$none', VPs1 = [V1-I|VPs]
    ).

% The names and the singletons in the dictionary D, in its order
extract_names2(D, Ns, Ns, Ss, Ss) :- var(D), !.
extract_names2(dic(Str,[Var|Sing],L,R), Ns, Ns_, Ss, Ss_) :-
    extract_names2(L, Ns, Ns1, Ss, Ss1),
    name(Name,Str),
    Eq = (Name=Var),
    Ns1 = [Eq|Ns2],
    ( var(Sing) ->
          Ss1 = [Eq|Ss2]
    ; Ss1 = Ss2
    ),
    extract_names2(R, Ns2, Ns_, Ss2, Ss_).

names_singletons([], [], []).
names_singletons([n(Eq,Single)|Names], [Eq|Ns], Ss) :-
    ( Single = true -> Ss = [Eq|Ss1] ; Ss = Ss1 ),
    names_singletons(Names, Ns, Ss1).

read_internal(Answer, Stream, CurIn, Variables, Tokens, Lines, Predicate) :-
    catch(read_internal(Answer, Stream, CurIn, Variables, Tokens, Lines),
          error(ErrorTerm,_),
          (set_input(CurIn), throw(error(ErrorTerm,Predicate)))).

read_internal(Answer, Stream, CurIn, Variables, Tokens, Lines) :-
    set_input(Stream),
    Lines = lines(Ln0,Ln1),
    ln0(Stream, Ln0),
    read_tokens(Tokens, Variables),
    ( Tokens = [] ->
        ln1(Stream, Ln1),
        Term = end_of_file
    ; clearerr(Stream), % Just in case we have reached eof
      read(Tokens, Variables, 1200, Term, LeftOver),
      all_read(LeftOver) ->
        ln1(Stream, Ln1), % get Ln1 after read/5 (it may read tokens again)
        the_syntax_error([], 0, _, _) % erase any leftovers
    ; % TODO: when current_prolog_flag(read_curly_blocks, on), tokens after '{' are not read yet, fetch some of them?
      ln1(Stream, Ln1),
      illegal_character_error(Tokens),
      syntax_error_data(Lines, Tokens, ErrorTerm),
      throw(error(ErrorTerm,'while reading'))
    ),
    set_input(CurIn),
    Answer = Term.

ln0(Stream, Ln0) :-
    line_count(Stream, L0), Ln0 is L0+1.
ln1(Stream, Ln1) :-
    line_position(Stream, Pos),
    line_count(Stream, L1), Ln1 is L1+sign(Pos).

% A character outside every syntax class, a bidirectional override
% (also in quoted text and comments), or an unknown escape, is the
% error, wherever it is
% (the parser cannot read past it, and it would report what it
% expected there instead); looked for only when the parse failed
illegal_character_error([]).
illegal_character_error([T|Ts]) :-
    ( error_token_message(T, Msg) ->
        retractall_fact('syntax error'(_,_)),
        length([T|Ts], AfterError),
        asserta_fact('syntax error'([Msg], AfterError))
    ; illegal_character_error(Ts)
    ).

error_token_message(illegal_character(_), 'illegal character').
error_token_message(bidi_override(_), 'bidi override (write it as an escape)').
error_token_message(unknown_escape(_), 'unknown escape sequence (a backslash is written \\\\)').
error_token_message(unpaired_bracket(_), 'bracket with no pair').
error_token_message(close_quote(_), 'closing quote with no opening one').
error_token_message(non_ascii_atom(_), 'unquoted atom beyond ASCII (the flag unicode_atoms is reject)').
error_token_message(badatom(_), 'invalid character code in constant sequence').

%   all_read(+Tokens)
%   checks that there are no unparsed tokens left over.
all_read(['.']) :- !.
all_read([unexpected(-1)|S]) :- !,
    syntax_error(['unexpected end of file'], S).
all_read([unexpected(0'\n)|S]) :- !,
    syntax_error(['unexpected new line'], S).
all_read(S) :-
    syntax_error(['operator expected after expression'], S).

%   expect(Token, TokensIn, TokensOut)
%   reads the next token, checking that it is the one expected, and
%   giving an error message if it is not.  It is used to look for
%   right brackets of various sorts, as they're all we can be sure of.
expect(Token, [Token|Rest], Out) :- !, Out=Rest.
expect(Token, S0, _) :-
    syntax_error([Token,' or operator expected'], S0).

%   I want to experiment with having the operator information held as
%   ordinary Prolog facts.  For the moment the following predicates
%   remain as interfaces to current_op.
%   current_prefixop(O -> Self, Rarg)
%   current_postfixop(O -> Larg, Self)
%   current_infixop(O -> Larg, Self, Rarg)

cant_start_expr(')').
cant_start_expr(']').
cant_start_expr('}').
cant_start_expr('|').
cant_start_expr(',').
cant_start_expr('.').


%   read(+TokenList, +Variables, +Precedence, -Term, -LeftOver)
%   parses a Token List in a context of given Precedence,
%   returning a Term and the unread Left Over tokens.

read([Token|RestTokens], Variables, Precedence, Term, LeftOver) :-
    read(Token, RestTokens, Variables, Precedence, Term, LeftOver).
read([], _Variables, _, _, _) :-
    syntax_error(['expression expected'], []).


%   read(+Token, +RestTokens, +Variables, +Precedence, -Term, -LeftOver)

read(X, _, _Variables, _, _, _) :- var(X), !, fail. % space saver
read(var(Variable,Name), ['('|S1], Variables, Precedence, Answer, S) :-
    current_prolog_flag(read_hiord, on),
    !,
    read(S1, Variables, 999, Arg1, S2),
    read_args(S2, Variables, RestArgs, S3), !,
    ( Name = "_" ->
      Term =.. ['',Arg1|RestArgs]
    ; Term =.. [call,Variable,Arg1|RestArgs]
    ),
    read_rest(S3, 0, Term, Variables, Precedence, Answer, S).
read(var(Variable,_), S0, Variables, Precedence, Answer, S) :- !,
    read_rest(S0, 0, Variable, Variables, Precedence, Answer, S).
read(atom(-), [number(Number)|S1], Variables, Precedence, Answer, S) :-
    number(Number), !,
    Negative is -Number,
    read_rest(S1, 0, Negative, Variables, Precedence, Answer, S).
read(atom(Functor), ['('|S1], Variables, Precedence, Answer, S) :- !,
    read(S1, Variables, 999, Arg1, S2),
    read_args(S2, Variables, RestArgs, S3), !,
    ( Term =.. [Functor,Arg1|RestArgs] ->
        read_rest(S3, 0, Term, Variables, Precedence, Answer, S)
    ; syntax_error(['maximum arity exceeded'],S3)
    ).
read(atom(Atom), S0, Variables, Precedence, Answer, S) :- !,
    ( Op = Atom,
      % TODO: the reader backtracks here! can it be rewritten in a deterministic way?
      current_prefixop(Op, Oprec, Aprec),
      S0 = [Token|_],
      \+ cant_start_expr(Token),
      ( Precedence < Oprec ->
          syntax_error(['prefix operator ',Op,' in context with precedence ',
                        Precedence], S0)
      ; read(S0, Variables, Aprec, Arg, S2),
        functor(Term, Op, 1),
        arg(1, Term, Arg),
        read_rest(S2, Oprec, Term, Variables, Precedence, Answer, S)
      )
    ; read_rest(S0, 0, Atom, Variables, Precedence, Answer, S)
    ).
read(number(Number), S0, Variables, Precedence, Answer, S) :-
    number(Number), !,
    read_rest(S0, 0, Number, Variables, Precedence, Answer, S).
read(doccomment(Col, Mark, Chars), S0, Variables, Precedence, Answer, S) :-
    % A doccomment read as a prefix operator (JFMC)
    Prec = Precedence,
    Right = Precedence,
    % TODO: Copied from prefix atoms, check again -- I removed
    % backtracking.
    S0 = [Token|_],
    \+ cant_start_expr(Token), !,
    read(S0, Variables, Right, Arg, S1),
    functor(Term, '\6\doccomment', 5),
    arg(1, Term, Col),
    arg(2, Term, Mark),
    arg(3, Term, prefix),
    arg(4, Term, Chars),
    arg(5, Term, Arg),
    read_rest(S1, Prec, Term, Variables, Precedence, Answer, S).
read(doccomment(Col, Mark, Chars), S0, Variables, Precedence, Answer, S) :- !,
    % A doccomment, not as an operator (JFMC) -- e.g., for end-of-file
    functor(Term, '\6\doccomment', 3),
    arg(1, Term, Col),
    arg(2, Term, Mark),
    arg(3, Term, Chars),
    ( S0 = [] -> % introduce fake '.', for doccomments ending files
        read_rest([.], 0, Term, Variables, Precedence, Answer, S)
    ; read_rest(S0, 0, Term, Variables, Precedence, Answer, S)
    ).
read('(', S1, Variables, Precedence, Answer, S) :- !,
    read(S1, Variables, 1200, Term, S2),
    expect(')', S2, S3), !,
    read_rest(S3, 0, Term, Variables, Precedence, Answer, S).
read(' (', S1, Variables, Precedence, Answer, S) :- !,
    read('(', S1, Variables, Precedence, Answer, S).
read('[', S1, Variables, Precedence, Answer, S) :- !,
    read_list(S1, Variables, Term, S3),
    ( atom(Term) -> % Term=[]
        read(atom(Term), S3, Variables, Precedence, Answer, S)
    ; read_rest(S3, 0, Term, Variables, Precedence, Answer, S)
    ).
read(open_bracket(Open, Close), S1, Variables, Precedence, Answer, S) :- !,
    read_bracket(Open, Close, S1, Variables, Term, S3),
    ( atom(Term) -> % Term='〈〉'
        read(atom(Term), S3, Variables, Precedence, Answer, S)
    ; read_rest(S3, 0, Term, Variables, Precedence, Answer, S)
    ).
read('{', S1, Variables, Precedence, Answer, S) :- !,
    read_curly(S1, Variables, Term, S3),
    ( atom(Term) -> % Term={}
        read(atom(Term), S3, Variables, Precedence, Answer, S)
    ; read_rest(S3, 0, Term, Variables, Precedence, Answer, S)
    ).
read(string(List), S0, Variables, Precedence, Answer, S) :- !,
    dq_mode(Mode),
    ( ( Mode = codes ; Mode = chars ) ->     % list modes: "..."||Tail allowed
        dq_text(Mode, List, Term),
        ( S0 = ['|','|'|S1] ->
            dlist(Term, Head, Tail),
            read(S1, Variables, 0, Tail, S2),
            read_rest(S2, 0, Head, Variables, Precedence, Answer, S)
        ; read_rest(S0, 0, Term, Variables, Precedence, Answer, S)
        )
    ; S0 = ['|','|'|_] ->                     % || meaningless in atom/string modes
        syntax_error(['|| only allowed when double_quotes is codes or chars'], S0)
    ; dq_text(Mode, List, Term),
      read_rest(S0, 0, Term, Variables, Precedence, Answer, S)
    ).
read(quoted_pair(Open, Close, List), S0, Variables, Precedence, Answer, S) :- !,
    % «text» is '«»'(Text), Text as for "text" (PIP 0112, 4.3)
    dq_mode(Mode),
    dq_text(Mode, List, Text),
    atom_codes(Name, [Open, Close]),
    functor(Term, Name, 1),
    arg(1, Term, Text),
    read_rest(S0, 0, Term, Variables, Precedence, Answer, S).
read(badatom(_), S0, _Variables, _, _, _) :- !,
    syntax_error(['invalid character code in constant sequence'], S0).
read('/* ...', S0, _Variables, _, _, _) :- !,
    syntax_error(['non-terminated /* comment'], S0).
read(Token, S0, _Variables, _, _, _) :-
    syntax_error([Token,' cannot start an expression'], S0).

% Effective double_quotes mode for a "..." token. read_string_data_type=on
% (deprecated) overrides to 'string'; otherwise the ISO double_quotes flag.
dq_mode(Mode) :-
    ( current_prolog_flag(read_string_data_type, on) -> Mode = string
    ; current_prolog_flag(double_quotes, Mode)
    ).

% The term of a "..." text in a double_quotes mode
dq_text(codes, L, L).
dq_text(chars, L, Cs) :- codes_to_chars(L, Cs).
dq_text(atom, L, A) :- atom_codes(A, L).
dq_text(string, L, S) :- % Ciao string term '\6\string'(L)
    functor(S, '\6\string', 1),
    arg(1, S, L).

% Map a list of character codes to the list of corresponding one-char atoms.
% (atom_codes/2 comes from engine(atomic_basic) via the prelude; no char_code/2.)
codes_to_chars([], []).
codes_to_chars([C|Cs], [Ch|Chs]) :- atom_codes(Ch, [C]), codes_to_chars(Cs, Chs).

% TODO: check again pending optim-comp issues:
%   - Add a flag called 'ReadingSentences'.  if ReadingSentences is
%     off, then merge the Variable dictionary used for the tokens and
%     term reading (when current_prolog_flag(read_curly_blocks, on))

% An opening bracket beyond ASCII has been read (PIP 0112, 4.3): as
% '{', the pair alone is the atom '〈〉' and around a term T it is
% '〈〉'(T), with the name of the two brackets
read_bracket(Open, Close, S1, Variables, Term, S) :-
    atom_codes(Name, [Open, Close]),
    ( S1 = [close_bracket(Close)|S] ->
        Term = Name
    ; read(S1, Variables, 1200, Arg, S2),
      ( S2 = [close_bracket(Close)|S] -> true
      ; atom_codes(CloseA, [Close]),
        syntax_error([CloseA, ' or operator expected'], S2)
      ),
      functor(Term, Name, 1),
      arg(1, Term, Arg)
    ).

% The token '{' has been read, now parses:
%   (a) '{' expr(1200) '}' or '{' '}'
%   (b) '{' sentences '}'
read_curly(S0, ParentVars, Term, S) :-
    read_curly_item(S0, ParentVars, Item, S1),
    ( Item = end_of_block -> % case 'a', no items
        Term = '{}', S = S1
    ; S1 = ['}'|S2] -> % case 'a', single item
        S = S2,
        item_term(Item, ParentVars, Term)
    ; S1 = ['.'|S2],
      current_prolog_flag(read_curly_blocks, on) -> % case 'b'
        add_item(Item, Out, Rest),
        read_curly_rest(S2, ParentVars, Rest, S),
        functor(Term, '\6\curly_block', 1),
        arg(1, Term, Out)
    ; ( current_prolog_flag(read_curly_blocks, on) ->
          syntax_error(['}, ., or operator expected'], S1)
      ; syntax_error(['} or operator expected'], S1)
      )
    ).

read_curly_rest(S0, ParentVars, Out, S) :-
    read_curly_item(S0, ParentVars, Item, S1),
    ( Item = end_of_block ->
        Out = [], % case 'b'
        S = S1
    ; S1 = ['.'|S2] ->
        add_item(Item, Out, Rest),
        read_curly_rest(S2, ParentVars, Rest, S)
    ; syntax_error(['. or operator expected'], S1)
    ).

% Add item to list (for curly block; its names are in the order of the
% dictionary, as there are no tokens to order them)
add_item(item(Lines, Term, Variables0), Out, Rest) :-
    Lines = lines(Ln0, Ln1),
    extract_names2(Variables0, VarNames, [], Singletons, []),
    Out = [sentence(Term, VarNames, Singletons, Ln0, Ln1)|Rest].

% From item to {} or {_} (not a curly block)
item_term(item(Term0), _ParentVars, Term) :- !,
    Term = {Term0}.
item_term(item(_, Term0, Variables0), ParentVars, Term) :- !,
    Term = {Term0},
    dic_insert(Variables0, ParentVars). % Insert Variables0 into parent

% Read a curly item:
%  - `end_of_block` if no more items ('}' found)
%  - `item(Lines,Term,Vars)` if reading from a suspension
%    (lines and item variable dictionary added)
%  - `item(Term)` otherwise
read_curly_item([], ParentVars, Item, S) :- !,
    % (tokenizer was suspended, continue reading)
    current_input(Stream),
    ln0(Stream, Ln0),
    read_tokens(S0, Variables0),
    ( S0 = ['}'|S1] ->
        Item = end_of_block, % no more items
        S = S1,
        dic_insert(Variables0, ParentVars) % Insert Variables0 into parent
    ; read(S0, Variables0, 1200, Term, S),
      ln1(Stream, Ln1),
      Item = item(lines(Ln0, Ln1), Term, Variables0)
    ).
read_curly_item(S0, ParentVars, Item, S) :- !,
    ( S0 = ['}'|S1] ->
        Item = end_of_block, % no more items
        S = S1
    ; read(S0, ParentVars, 1200, Term, S),
      Item = item(Term)
    ).

% dic_insert(DicFrom, DicTo): Insert the variables from DicFrom to
%   DicTo (properly merging the singleton annotations).
dic_insert(Dic, _DicTo) :- var(Dic), !.
dic_insert(dic(K,Node0,L,R), DicTo) :-
    dic_lookup(DicTo, K, Node, _),
    ( var(Node) ->
        Node = Node0 % not in DicTo, preserve singletons
    ; % both in DicFrom and DicTo, not a singleton
      Node = Node0,
      Node = [_|[]]
    ),
    dic_insert(L, DicTo),
    dic_insert(R, DicTo).

%   read_rest(+Tokens, +LPrec, +Term, +Variables, +Prec, -Answer, -LeftOver)
%   is called by read/4 after it has read a primary (the Term).  It
%   checks for following postfix or infix operators.  The tokens
%   Tokens-LeftOver are parsed and combined with Term into Answer;
%   LPrec and Prec are the lower and upper bounds for the precedence
%   of the topmost operator.

read_rest([atom(F)|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    % operator that is both infix and postfix
    current_infixop(F, L, O, R),
    Precedence >= O, LPrec =< L,
    current_postfixop(F, L1, O1),
    Precedence >= O1, LPrec =< L1,
    !,
    % TODO: can nondet code be avoided here? (jfmc)
    ( % try infix
      read(S1, Variables, R, Other, S2),
      infix_functor(F, Expr),
      arg(1, Expr, Term),
      arg(2, Expr, Other),
      read_rest(S2, O, Expr, Variables, Precedence, Answer, S)
    ; % try postfix
%     display(user_error, retryied(F)), nl(user_error),
      functor(Expr, F, 1),
      arg(1, Expr, Term),
      read_rest(S1, O1, Expr, Variables, Precedence, Answer, S)
    ).
read_rest([atom(F)|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    current_infixop(F, L, O, R),
    Precedence >= O, LPrec =< L, !,
    % read infix
    read(S1, Variables, R, Other, S2),
    infix_functor(F, Expr),
    arg(1, Expr, Term),
    arg(2, Expr, Other),
    read_rest(S2, O, Expr, Variables, Precedence, Answer, S).
read_rest([atom(F)|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    current_postfixop(F, L, O),
    Precedence >= O, LPrec =< L, !,
    % read postfix
    functor(Expr, F, 1),
    arg(1, Expr, Term),
    read_rest(S1, O, Expr, Variables, Precedence, Answer, S).
read_rest([doccomment(Col, Mark, Chars)|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    % A doccomment read as a postfix operator (JFMC)
    L = Precedence,
    O = Precedence,
    Precedence >= O, LPrec =< L,
    !,
    functor(Expr, '\6\doccomment', 5),
    arg(1, Expr, Col),
    arg(2, Expr, Mark),
    arg(3, Expr, postfix),
    arg(4, Expr, Chars),
    arg(5, Expr, Term),
    read_rest(S1, O, Expr, Variables, Precedence, Answer, S).
read_rest([F|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    ( F = '[' -> Op = '[]' ; F = '{' -> Op = '{}' ),
    % jfmc: extended syntax for postfix blocks
    current_prolog_flag(read_postfix_blocks, on),
%   display(user_error, o(Op,L,O)), nl(user_error),
    current_postfixop(Op, L, O),
%   display(user_error, o2(Op,L,O)), nl(user_error),
    Precedence >= O, LPrec =< L,
    !,
    functor(Expr, '\6\postfix_block', 2),
    arg(1, Expr, Term),
    arg(2, Expr, Block),
    ( F = '[' -> read_list(S1, Variables, Block, S3)
    ; F = '{' -> read_curly(S1, Variables, Block, S3)
    ),
    read_rest(S3, O, Expr, Variables, Precedence, Answer, S).
read_rest([','|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    Precedence >= 1000, LPrec < 1000, !,
    read(S1, Variables, 1000, Next, S2),
    read_rest(S2, 1000, (Term,Next), Variables, Precedence, Answer, S).
read_rest(['|'|S1], LPrec, Term, Variables, Precedence, Answer, S) :-
    current_infixop('|', L, O, R),
    Precedence >= O, LPrec =< L, !,
    read(S1, Variables, R, Next, S2),
    read_rest(S2, O, '|'(Term,Next), Variables, Precedence, Answer, S).
read_rest(S, _, Term, _Variables, _, Term, S).

infix_functor('.', Expr) :-
    current_prolog_flag(read_infix_dot, on), !,
    functor(Expr, '\6\dot', 2).
infix_functor(F, Expr) :-
    functor(Expr, F, 2).

%   read_args(+Tokens, +Variables, -TermList, -LeftOver)
%   parses {',' expr(999)} ')' and returns a list of terms.

read_args([','|S1], Variables, TermList, S) :- !,
    TermList = [Term|Rest],
    read(S1, Variables, 999, Term, S2),
    read_args(S2, Variables, Rest, S).
read_args([')'|S1], _Variables, TermList, S) :- !,
    TermList = [],
    S = S1.
read_args(S, _Variables, _, _) :-
    syntax_error([', or ) expected in arguments'], S).

read_list(S1, Variables, Term, S3) :-
    ( S1 = [']'|S2] ->
        Term = '[]',
        S3 = S2
    ; read(S1, Variables, 999, Arg1, S2),
      read_list_rest(S2, Variables, RestArgs, S3), !,
      Term = [Arg1|RestArgs]
    ).

%   read_list_rest(+Tokens, +Variables, -TermList, -LeftOver)
%   parses {',' expr(999)} ['|' expr(999)] ']' and returns a list of terms.

read_list_rest([','|S1], Variables, TermList, S) :- !,
    TermList = [Term|Rest],
    read(S1, Variables, 999, Term, S2),
    read_list_rest(S2, Variables, Rest, S).
read_list_rest(['|'|S1], Variables, Rest, S) :- !,
    read(S1, Variables, 999, Rest, S2),
    expect(']', S2, S), !.
read_list_rest([']'|S1], _Variables, TermList, S) :- !,
    TermList = [],
    S = S1.
read_list_rest(S, _Variables, _, _) :-
    syntax_error([', | or ] expected in list'], S).

:- data 'syntax error'/2.

:- on_abort(retractall_fact('syntax error'(_,_))).

% Annotate a syntactical error, where Tokens are the unparsed tokens
syntax_error(Message, Tokens) :-
    length(Tokens, AfterError),
    asserta_fact('syntax error'(Message, AfterError)), !,
    fail.

syntax_error_data(lines(Ln0, Ln1), Tokens, ErrorTerm) :-
    ErrorTerm = syntax_error([Ln0,Ln1,Msg,ErrorLoc]),
    the_syntax_error([], 1000000, Msg0, AfterError),
    tokens_items(Msg0, Msg),
    length(Tokens, Length),
    BeforeError is Length-AfterError,
    error_localization(Tokens, BeforeError, '', ErrorLoc).

the_syntax_error(Msg0, AfterError0, Msg, AfterError) :-
    current_fact('syntax error'(Msg1,AfterError1), Ptr), !,
    erase(Ptr),
    ( AfterError0 > AfterError1 ->
        the_syntax_error(Msg1, AfterError1, Msg, AfterError)
    ; the_syntax_error(Msg0, AfterError0, Msg, AfterError)
    ).
the_syntax_error(Msg, AfterError, Msg, AfterError).

error_localization(L, 0, _, Msg) :- !,
    Msg = ['\n','** here **','\n'|Msg_],
    error_localization(L, -1, '', Msg_).
error_localization([T|Ts], BeforeError, Sep0, [Sep,I|Is]) :-
    separator(T, Sep0, Sep),
    token_item(T, I),
    Left is BeforeError-1,
    error_localization(Ts, Left, ' ', Is).
error_localization([], _, _, []).

tokens_items([], []).
tokens_items([T|Ts], [I|Is]) :-
    token_item(T, I),
    tokens_items(Ts, Is).

token_item(atom(X),    X    ) :- !.
token_item(number(X),  X    ) :- !.
token_item(var(_,X),   $$(X)) :- !.
token_item(badatom(_), '') :- !. % TODO: was $$(X) in optim_comp
token_item(unexpected(-1), '') :- !.
token_item(unexpected(X), $$(S)) :- !, S = [X].
token_item(illegal_character(X), $$(S)) :- !, S = [X].
token_item(open_bracket(X, _), $$(S)) :- !, S = [X].
token_item(close_bracket(X), $$(S)) :- !, S = [X].
token_item(unpaired_bracket(X), $$(S)) :- !, S = [X].
token_item(quoted_pair(X, Y, Z), $$(S)) :- !, append([X|Z], [Y], S).
token_item(close_quote(X), $$(S)) :- !, S = [X].
token_item(non_ascii_atom(X), X) :- !.
token_item(unknown_escape(X), $$([0'\\,X])) :- !.
token_item(bidi_override(_), '<bidi override>') :- !. % (not the character: it reorders the text around it)
token_item(string(X),  $$(S)) :- !, append([0'"|X], """", S).
token_item(X,          X).

separator('(' , _, '') :- !.
separator(' (', _, '') :- !.
separator(_, Sep, Sep).

% --

:- data second_prompt/1.

:- pred second_prompt(?Old, ?New) => atom * atom # "Changes the prompt
    (the @em{second prompt}, as opposed to the first one, used by
    the toplevel) used by @pred{read/2} and friends to @var{New},
    and returns the current one in @var{Old}.".

second_prompt('   ').

second_prompt(Old, New) :-
    (atom(New) ->
         retract_fact(second_prompt(Old)),
         asserta_fact(second_prompt(New))
    ; New = Old,
      current_fact(second_prompt(Old))
    ), !.

:- doc(bug, "The comma cannot be redefined as an operator, it is
   defined in any case as op(1000, xfy,[',']).").
