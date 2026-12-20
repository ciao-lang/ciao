:- module(write,[
    write_term/3, write_term/2,
    write_option/1,
    write/2, write/1,
    writeq/2, writeq/1,
    write_canonical/2, write_canonical/1,
    print/2, print/1, printq/2, printq/1,
    portray_clause/2, portray_clause/1,
    numbervars/3, prettyvars/1,
    printable_char/1, printable_unit/3
], [assertions, nortchecks, nativeprops, isomodes, define_flag]).

:- use_module(library(operators)).
:- use_module(library(sort)).
:- use_module(library(dict), [dic_from_list/2, dic_get/3]).
:- use_module(engine(internals), ['$atom_mode'/2]).
:- use_module(engine(stream_basic)).
:- use_module(engine(io_basic)).
:- use_module(engine(runtime_control), [current_prolog_flag/2]).
:- use_module(engine(attributes)).

:- doc(title,"Term output").  

:- doc(author,"Richard A. O'Keefe (original version)").
:- doc(author,"Mats Carlsson (changes)").
:- doc(author,"Daniel Cabeza (changes)").
:- doc(author,"Manuel Hermenegildo (changes)").
:- doc(author,"Manuel Carro (changes)").

:- doc(module,"This library provides different predicates for term
       output, additional to the kernel predicates
       @pred{display/1}-@pred{display/2} and
       @tt{displayq/1}-@tt{displayq/2}. All the predicates defined
       in ISO-Prolog are included, plus other traditionally
       provided by Prolog Implementations. Output predicates are
       provided in two versions: one that uses the current output
       stream and another in which the stream is specified
       explicitly, as an additional first argument.").

:- doc(define_flag/3,"Defines flags as follows:
    @includedef{define_flag/3}
    (See @ref{Runtime system control and flags}).

    If flag is @tt{on}, lists which may be written as strings are.").

define_flag(write_strings, [on,off], off).

writeq_quick(Term) :- var(Term), displayq(Term).
writeq_quick(Term) :- atomic(Term), displayq(Term).

canonical_quick(Term) :- var(Term), displayq(Term).
canonical_quick(Term) :- atomic(Term), \+ solo_outside_pattern_syntax(Term), displayq(Term).

write_quick(Term) :- var(Term), display(Term).
write_quick(Term) :- atomic(Term), display(Term).

:- pred write_term(@Stream, ?Term, +OptList) :
   stream * term * list(write_option) +  iso

   # "Outputs the term @var{Term} to the stream @var{Stream}, with the
      list of write-options @var{OptList}. See @pred{write_option/1}
      type for default options.".

write_term(Stream, Term, OptList) :-
    write_to(Stream, write_term(OptList), Term, write_term/3-1).

% Write Term to Stream with the writer W (see write_with/2), as the
% current output for that write; the current output is restored also
% when the write fails or raises an exception.  Where: the culprit of
% an error in Stream.
write_to(Stream, W, Term, Where) :-
    current_output(Curr),
    catch(set_output(Stream), error(ErrT, _), throw(error(ErrT, Where))),
    ( catch(write_with(W, Term), E, (set_output(Curr), throw(E))) ->
        set_output(Curr)
    ; set_output(Curr),
      fail
    ).

write_with(write_term(OptList), Term) :- write_term_internal(Term, OptList, 3).
write_with(write_canonical, Term) :- write_canonical(Term).
write_with(print, Term) :- print(Term).
write_with(printq, Term) :- printq(Term).
write_with(write, Term) :- write(Term).
write_with(writeq, Term) :- writeq(Term).
write_with(portray_clause, Term) :- portray_clause(Term).


:- pred write_term(?Term, +OptList): term * list(write_option) + iso

   # "Behaves like @tt{current_output(S),
      write_term(S,Term,OptList)}.".

write_term(Term, OptList) :-
    write_term_internal(Term, OptList, 2).

write_term_internal(Term, OptList, N) :-
    Default = options(false,false,false,false,1000000,[]),
    compute_options(OptList, N, Default, 1200, Options0, Priority),
    last_pattern_syntax_solo(OptList, false, PSS),
    quote_solo(PSS, Options0, Options),
    write_out(Term, Options, Priority, 0, 0, '(', 2'100, _).

% The value of the last option pattern_syntax_solo/1 (if any)
last_pattern_syntax_solo([], PSS, PSS).
last_pattern_syntax_solo([Opt|Opts], PSS0, PSS) :-
    ( Opt = pattern_syntax_solo(PSS1) -> true ; PSS1 = PSS0 ),
    last_pattern_syntax_solo(Opts, PSS1, PSS).

% With quoted(true) and pattern_syntax_solo(true), the quote mode is
% pattern_syntax (see write_atom/4)
quote_solo(true, options(true,IO,NV,Pr,Li,VNs), Options) :- !,
    Options = options(pattern_syntax,IO,NV,Pr,Li,VNs).
quote_solo(_, Options, Options).


:- prop write_option(Opt) 
    # "@var{Opt} is a valid write option.".

:- doc(write_option/1, "@var{Opt} is a valid write option which
 affects the predicate @tt{write_term/3} and similar ones. Possible
 write_options are: @begin{itemize} @item @bf{quoted(}@em{bool}@bf{):}
 If @em{bool} is @tt{true}, atoms and functors that can't be read back
 by @pred{read_term/3} are quoted, if it is @tt{false}, each atom and
 functor is written as its name. Default value is @tt{false}.

 @item @bf{ignore_ops(}@em{flag}@bf{):} If @em{flag} is @tt{true},
 each compound term is output in functional notation, if it is
 @tt{ops}, curly bracketed notation and list notation is enabled when
 outputing compound terms, if it is @tt{false}, also operator notation
 is enabled when outputing compound terms. Default value is
 @tt{false}.

 @item @bf{numbervars(}@em{bool}@bf{):} If @em{bool} is
 @tt{true}, a term of the form @tt{'$VAR'(N)} where @tt{N} is an
 integer, is output as a variable name consisting of a capital letter
 possibly followed by an integer, a term of the form @tt{'$VAR'(Atom)}
 where @tt{Atom} is an atom, as this atom (without quotes), and a term
 of the form @tt{'$VAR'(String)} where @tt{String} is a character
 string, as the atom corresponding to this character string.  See
 predicates @tt{numbervars/3} and @tt{prettyvars/1}.  If @em{bool} is
 @tt{false} this cases are not treated in any special way.  Default
 value is @tt{false}.
 
 @item @bf{portrayed(}@em{bool}@bf{):} If @em{bool} is @tt{true}, then 
 call multifile predicates @pred{portray/1} and @pred{portray_attribute/2},
 to provide the user handlers for pretty printing some terms.
 @tt{portray_attribute/2} is called whenever an attributed variable is to be
 printed, @tt{portray/1} is called whenever a non-variable term is to be
 printed.  If either call succeeds, then it is assumed that the term has been
 output, else it is printed as usual.  If @em{bool} is @tt{false}, these
 predicates are not called. Default value is @tt{false}.  This option is 
 set by the toplevel when writing the final values of variables, and by the
 debugging package when writing the goals in the tracing messages.  Thus you
 can vary the forms of these messages if you wish.

 @item @bf{max_depth(}@em{depth}@bf{):} @em{depth} is a positive integer or
 cero. If it is positive, it denotes the depth limit on printing compound
 terms. If it is cero, there is no limit. Default value is @tt{0} (no limit).

 @item @bf{priority(}@em{prio}@bf{):} @em{prio} is an integer between 1 and 1200.
 If the term to be printed has higher priority than @em{prio}, it will be
 printed parenthesized.  Default value is 1200 (no term parenthesized).

 @item @bf{pattern_syntax_solo(}@em{bool}@bf{):} If @em{bool} is
 @tt{true} (and @tt{quoted(true)}), an atom of one symbol beyond ASCII
 that is not in the Unicode set @tt{Pattern_Syntax} is also quoted
 (e.g., @tt{'€'}, but not @tt{≤}): that set never changes, so the text
 reads back the same with later versions of Unicode (as proposed in
 PIP 0112).  Default value is @tt{false} (@pred{write_canonical/1}
 sets it).

 @item @bf{variable_names(}@em{list}@bf{):} @em{list} is a list of
 @tt{Name=Var} pairs, with @tt{Name} an atom, as @pred{read_term/2} gives
 it: each variable @tt{Var} is output as its @tt{Name}, without quotes
 (whatever the characters of @tt{Name}).  If a variable is more than once
 in the list, the first name is used; pairs where @tt{Var} is not a
 variable are ignored.  The list is sorted once; finding the name of a
 variable costs the logarithm of its length.  Default value is @tt{[]}.

@end{itemize}").

write_option(quoted(Qt)) :- boolean(Qt).
write_option(ignore_ops(IO)) :- ignore_ops_flag(IO).
write_option(numbervars(NV)) :- boolean(NV).
write_option(portrayed(Pr)) :- boolean(Pr).
write_option(max_depth(MD)) :- integer(MD), MD >= 0.
write_option(priority(Prio)) :- integer(Prio), Prio >= 1, Prio =< 1200.
write_option(pattern_syntax_solo(PSS)) :- boolean(PSS).
write_option(variable_names(VNs)) :- var_names(VNs).

var_names([]).
var_names([Name=_|VNs]) :- atom(Name), var_names(VNs).

compute_options(V, N, _, _, _, _) :- var(V), !,
    throw(error(instantiation_error, write_term/N-N)).
compute_options([], _, Options, Prio, Options, Prio) :- !.
compute_options([Opt|Opts], N, Options1, Prio1, Options, Prio) :- !,
    one_opt(Opt, N, Options1, Prio1, Options2, Prio2),
    compute_options(Opts, N, Options2, Prio2, Options, Prio).
compute_options(Opts, N, _, _, _, _) :-
    throw(error(type_error(list, Opts), write_term/N-N)).

one_opt(V, N, _, _, _, _) :- var(V), !,
    throw(error(instantiation_error, write_term/N-N)).
one_opt(Opt, N, _, _, _, _) :- unbound_opt(Opt), !,
    throw(error(instantiation_error, write_term/N-N)).
one_opt(quoted(Qt),     _, options(_ ,IO,NV,Pr,Li,VNs), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :- boolean(Qt), !.
one_opt(ignore_ops(IO), _, options(Qt,_ ,NV,Pr,Li,VNs), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :- ignore_ops_flag(IO), !.
one_opt(numbervars(NV), _, options(Qt,IO,_, Pr,Li,VNs), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :- boolean(NV), !.
one_opt(portrayed(Pr),  _, options(Qt,IO,NV,_, Li,VNs), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :- boolean(Pr), !.
one_opt(max_depth(MD),  _, options(Qt,IO,NV,Pr,_ ,VNs), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :-
                       integer(MD), MD >= 0, !,
                       (MD = 0 -> Li = 1000000; Li = MD).
one_opt(priority(Prio), _, Opts, _, Opts, Prio) :-
    integer(Prio), Prio >= 1, Prio =< 1200, !.
one_opt(pattern_syntax_solo(PSS), _, Opts, Prio, Opts, Prio) :-
    boolean(PSS), !. % (see last_pattern_syntax_solo/3)
one_opt(variable_names(VNs0), N, options(Qt,IO,NV,Pr,Li,_), Prio,
                       options(Qt,IO,NV,Pr,Li,VNs), Prio) :-
    check_var_names(VNs0, VNs0, N), !,
    var_names_dic(VNs0, VNs).
one_opt(Opt, N, _, _, _, _) :-
    throw(error(domain_error(write_option, Opt), write_term/N-N)).

% A write option whose value is unbound
unbound_opt(quoted(V)) :- var(V).
unbound_opt(ignore_ops(V)) :- var(V).
unbound_opt(numbervars(V)) :- var(V).
unbound_opt(portrayed(V)) :- var(V).
unbound_opt(max_depth(V)) :- var(V).
unbound_opt(priority(V)) :- var(V).
unbound_opt(pattern_syntax_solo(V)) :- var(V).

% The dictionary from each variable to its name ([] if none)
var_names_dic(VNs, Dic) :-
    var_name_pairs(VNs, KVs),
    ( KVs = [] -> Dic = [] ; dic_from_list(KVs, Dic) ).

var_name_pairs([], []).
var_name_pairs([Name=V|VNs], KVs) :-
    ( var(V) -> KVs = [V-Name|KVs1] ; KVs = KVs1 ),
    var_name_pairs(VNs, KVs1).

% Check the value VNs (all of it: AllVNs) of variable_names/1
check_var_names(VNs, AllVNs, N) :-
    ( var(VNs) -> Error = instantiation_error
    ; VNs = [] -> true
    ; VNs = [VN|VNs1] ->
        ( var(VN) -> Error = instantiation_error
        ; VN = (Name=_) ->
            ( var(Name) -> Error = instantiation_error
            ; atom(Name) -> check_var_names(VNs1, AllVNs, N)
            ; Error = domain_error(write_option, variable_names(AllVNs))
            )
        ; Error = domain_error(write_option, variable_names(AllVNs))
        )
    ; Error = domain_error(write_option, variable_names(AllVNs))
    ),
    ( var(Error) -> true
    ; throw(error(Error, write_term/N-N))
    ).

:- prop boolean(Bool)
    # "@var{Bool} is either the atom @tt{true} or the atom @tt{false}.".

boolean(true).
boolean(false).

:- prop ignore_ops_flag(Flag)
    # "@var{Flag} is either the atom @tt{true}, the atom
      @tt{false} or the atom @tt{ops}.".

ignore_ops_flag(true).
ignore_ops_flag(ops).
ignore_ops_flag(false).


:- pred write_canonical(@Stream, ?Term) : stream * term + iso
       # "Behaves like @tt{write_term(Stream, Term, [quoted(true),
      ignore_ops(true), pattern_syntax_solo(true)])}.  The output of
      this predicate can
      always be parsed by @pred{read_term/2} even if the term
      contains special characters or if operator declarations have
      changed.".

write_canonical(Stream, Term) :-
    write_to(Stream, write_canonical, Term, write_canonical/2-1).


:- pred write_canonical(?Term) : term + iso
    # "Behaves like @tt{current_output(S), write_canonical(S,Term)}.".

write_canonical(Term) :-
    canonical_quick(Term), !.
write_canonical(Term) :-
    Options = options(pattern_syntax,true,false,false,1000000,[]),
    write_out(Term, Options, 1200, 0, 0, '(', 2'100, _).

:- pred print(@Stream, ?Term): stream * term
    # "Behaves like @tt{write_term(Stream, Term,
       [numbervars(true), portrayed(true)])}.".

print(Stream, Term) :-
    write_to(Stream, print, Term, print/2-1).

:- pred print(?Term): term
    # "Behaves like @tt{current_output(S), print(S,Term)}.".

print(Term) :-
    Options = options(false,false,true,true,1000000,[]),
    write_out(Term, Options, 1200, 0, 0, '(', 2'100, _).

:- pred printq(@Stream, ?Term): stream * term
    # "Behaves like @tt{write_term(Stream, Term,
       [quoted(true), numbervars(true), portrayed(true)])}.".

printq(Stream, Term) :-
    write_to(Stream, printq, Term, printq/2-1).

:- pred printq(?Term): term
    # "Behaves like @tt{current_output(S), printq(S,Term)}.".

printq(Term) :-
    Options = options(true,false,true,true,1000000,[]),
    write_out(Term, Options, 1200, 0, 0, '(', 2'100, _).

:- trust pred write(@Stream, ?Term): stream * term + (iso, is_det)
    # "Behaves like @tt{write_term(Stream, Term, [numbervars(true)])}.".

write(Stream, Term) :-
    write_to(Stream, write, Term, write/2-1).

:- trust pred write(?Term): term + (iso, is_det)
    # "Behaves like @tt{current_output(S), write(S,Term)}.".

write(Term) :-
    write_quick(Term), !.
write(Term) :-
    Options = options(false,false,true,false,1000000,[]),
    write_out(Term, Options, 1200, 0, 0, '(', 2'100, _).

:- trust pred writeq(@Stream, ?Term): stream * term + (iso, is_det)
    # "Behaves like @tt{write_term(Stream, Term, [quoted(true),
      numbervars(true)])}.".

writeq(Stream, Term) :-
    write_to(Stream, writeq, Term, writeq/2-1).

:- trust pred writeq(?Term): term + (iso, is_det)
    # "Behaves like @tt{current_output(S), writeq(S,Term)}.".

writeq(Term) :-
    writeq_quick(Term), !.
writeq(Term) :-
    Options = options(true,false,true,false,1000000,[]),
    write_out(Term, Options, 1200, 0, 0, '(', 2'100, _).

%   writes a parenthesis if the context demands it.
%   Context = 2'000 for alpha
%   Context = 2'001 for quote
%   Context = 2'010 for other
%   Context = 2'100 for punct

maybe_open_paren(P, Prio, Lpar, '(', _, 2'100) :-
    P > Prio, !,
    display(Lpar).
maybe_open_paren(_, _, Lpar, Lpar, C, C).

maybe_close_paren(P, Prio, _, 2'100) :-
    P > Prio, !,
    display(')').
maybe_close_paren(_, _, C, C).



%   maybe_space(LeftContext, TypeOfToken)
%   generates spaces as needed to ensure that two successive
%   tokens won't run into each other.

maybe_space(Ci, Co) :-
    (   Ci\/Co<2'100, Ci#Co<2'010 -> put_code(0' )
    ;   true
    ).

/*
sticky_contexts(alpha, alpha).
sticky_contexts(quote, quote).
sticky_contexts(other, other).
sticky_contexts(alpha, quote).
sticky_contexts(quote, alpha).
*/

:- pred printable_char(+Char): character_code # 
"@var{Char} is the code of a character which can be printed.".

printable_char(V) :- var(V), !, fail.
printable_char(9).  % TAB
printable_char(10). % NEWLINE
printable_char(32). % SPACE
printable_char(B) :-
    integer(B), B > 32, B =< 0x10FFFF,
    \+ (B >= 0xD800, B =< 0xDFFF), % (code_class/2 rejects surrogates)
    code_class(B, C), C > 0, C < 7. % Not layout, not a byte that is not UTF-8

%   printable_unit(Codes, Unit, Rest)
%
%   Unit is the prefix of Codes making up one character that can be
%   written literally between double quotes, and Rest is what follows.
%   Other codes (layout other than tab, newline and space, the codes
%   of bytes that are not valid UTF-8, see engine(io_basic)) are
%   written outside the string, using the "..."||[...] form.

printable_unit([C|Cs], [C], Cs) :-
    printable_char(C).

%   write_out(Term, Options, Prio, PrePrio, Depth, Lpar, Ci, Co)
%   writes out a Term given Options
%   at nesting depth Depth
%   in a context of priority Priority (that is, expressions with
%   greater priority must be parenthesized),
%   and prefix operators =< PrePrio must be parenthesized,
%   where the last token to be
%   written was of type Ci, and reports that the last token it wrote
%   was of type Co.

%% Print hooks

:- multifile portray_attribute/2.

:- pred portray_attribute(Attr, Var) : nonvar * var # "@em{A user
defined predicate.} When an attributed variable @var{Var} is about to
be printed, this predicate receives the variable and its attribute
@var{Attr}.  The predicate should either print something based on
@var{Attr} or @var{Var}, or do nothing and fail. In the latter case,
the default printer (@pred{write/1}) will print the attributed
variable like an unbound variable, e.g. @tt{_673}.".

:- multifile portray/1.


:- trust pred portray(T) : term(T) => term(T)
   # "@em{A user defined predicate.} This should either print the @var{Term}
      and succeed, or do nothing and fail.  In the latter case, the default
      printer (@tt{write/1}) will print the @var{Term}.".

write_out(Term, Options, _, _, _, _, Ci, Co) :-
    var(Term), !,
    Options = options(_,_,_,Pr,_,VNs),
    write_var(VNs, Pr, Term, Ci, Co).
write_out(_, Options, _, _, Depth, _, Ci, 2'010) :-
    Options = options(_,_,_,_,Limit,_),
    Depth >= Limit, !,
    maybe_space(Ci, 2'010),
    display(...).
write_out('$VAR'(N), Options, _, _, _, _, Ci, Co) :-
    Options = options(_,_,true,_,_,_),
    write_VAR(N, Ci, Co), !.
write_out(Term, Options, _, _, _, _, _, 2'000) :-
    Options = options(_,_,_,true,_,_),
    (   \+ portray(Term) ->
        fail                 % portray might bind variables
    ;   true
    ), !.
write_out(Atom, Options, _, PrePrio, _, Lpar, _, 2'100) :-
    atom(Atom),
    current_prefixop(Atom, P, _),
    P =< PrePrio, !,
    display(Lpar),
    Options = options(Quote,_,_,_,_,_),
    write_atom(Quote, Atom, 2'100, _),
    put_code(0')).
write_out(Atom, Options, _, _, _, _, Ci, Co) :-
    atom(Atom), !,
    Options = options(Quote,_,_,_,_,_),
    write_atom(Quote, Atom, Ci, Co).
write_out(N, _, _, _, _, _, Ci, 2'000) :-
    number(N), !,
    ( ( N < 0 ; N == -0.0 ; N == -0.Nan ) ->
        % We are using -0.0 because such number
        % exists in IEEE 754 specification
        maybe_space(Ci, 2'010)
    ; maybe_space(Ci, 2'000)
    ),
    displayq(N).
write_out(Term, Options, _, _, Depth, _, Ci, 2'100) :-
    Options = options(Quote,true,_,_,_,_), % Ignore lists and operators
    functor(Term, Atom, Arity), !,
    write_atom(Quote, Atom, Ci, _),
    Depth1 is Depth+1,
    write_args(0, Arity, Term, Options, Depth1).
% Handle {...}, lists and operators
write_out({Term}, Options, _, _, Depth, _, _, 2'100) :- !,
    put_code(0'{),
    Depth1 is Depth+1,
    write_out(Term, Options, 1200, 0, Depth1, '(', 2'100, _),
    put_code(0'}).
write_out(Term, Options, _, _, Depth, _, _, 2'100) :-
    functor(Term, Name, 1),
    bracket_pair(Name, Open, Close), !,  % '〈〉'(T) as 〈T〉, as {T}
    put_code(Open),
    Depth1 is Depth+1,
    arg(1, Term, Arg),
    write_out(Arg, Options, 1200, 0, Depth1, '(', 2'100, _),
    put_code(Close).
write_out(Str, Options, _, _, Depth, _, _, Co) :-
    current_prolog_flag(write_strings, on),
    printable_unit(Str, Unit, Tail), !,
    put_code(0'"),  % print characters after '"'
    put_string_codes(Unit),
    Depth1 is Depth+1,
    write_string_tail(Tail, Options, Depth1, Co).
write_out([Head|Tail], Options, _, _, Depth, _, _, 2'100) :- !,
    put_code(0'[),
    Depth1 is Depth+1,
    write_out(Head, Options, 999, 0, Depth1, '(', 2'100, _),
    write_tail(Tail, Options, Depth1).
write_out(Term, Options, _, _, Depth, _, Ci, 2'100) :-
    Options = options(Quote,ops,_,_,_,_), % Ignore operators
    functor(Term, Atom, Arity), !,
    write_atom(Quote, Atom, Ci, _),
    Depth1 is Depth+1,
    write_args(0, Arity, Term, Options, Depth1).
write_out((A,B), Options, Prio, _, Depth, Lpar, Ci, Co) :- !,
    %  This clause stops writeq quoting commas.
    Depth1 is Depth+1,
    maybe_open_paren(1000, Prio, Lpar, Lpar1, Ci, C1),
    write_out(A, Options, 999, 0, Depth1, Lpar1, C1, _),
    put_code(0',),
    write_out(B, Options, 1000, 1000, Depth1, '(', 2'100, C2),
    maybe_close_paren(1000, Prio, C2, Co).
write_out(Term, Options, Prio, PrePrio, Depth, Lpar, Ci, Co) :-
    functor(Term, F, N),
    Depth1 is Depth+1,
    Options = options(Quote,_,_,_,_,_),
    write_out_(N, F, Term, Quote, Options, Prio, PrePrio, Depth1, Lpar, Ci, Co).

write_out_(1, F, Term, Quote, Options, Prio, _, Depth, Lpar, Ci, Co) :-
    current_postfixop(F, P, O), !,
    (current_infixop(F, _, _, _) -> O1=1200; O1=O),
    maybe_open_paren(O1, Prio, Lpar, Lpar1, Ci, C1),
    arg(1, Term, A),
    write_out(A, Options, P, 1200, Depth, Lpar1, C1, C2),
    write_atom(Quote, F, C2, C3),
    maybe_close_paren(O1, Prio, C3, Co).
write_out_(1, F, Term, Quote, Options, Prio, PrePrio, Depth, Lpar, Ci, Co) :-
    current_prefixop(F, O, P),
    arg(1, Term, A),
    (number(A) -> F \== - ; true), !,
    (PrePrio=1200 -> O1 is P+1; O1=O),      % for "fy X yf" etc. cases
    maybe_open_paren(O1, Prio, Lpar, _, Ci, C1),
    write_atom(Quote, F, C1, C2),
    write_out(A, Options, P, P, Depth, ' (', C2, C3),
    maybe_close_paren(O1, Prio, C3, Co).
write_out_(2, F, Term, Quote, Options, Prio, PrePrio, Depth, Lpar, Ci, Co) :-
    current_infixop(F, P, O, Q), !,
    (PrePrio=1200 -> O1 is Q+1; O1=O),      % for "U xfy X yf" etc. cases
    maybe_open_paren(O1, Prio, Lpar, Lpar1, Ci, C1),
    arg(1, Term, A),
    write_out(A, Options, P, 1200, Depth, Lpar1, C1, C2),
    ( F = '|' ->
        write_atom(false, '|', C2, C3)
    ; write_atom(Quote, F, C2, C3)
    ),
    arg(2, Term, B),
    write_out(B, Options, Q, Q, Depth, '(', C3, C4),
    maybe_close_paren(O1, Prio, C4, Co).
write_out_(N, F, Term, Quote, Options, _, _, Depth, _, Ci, 2'100) :-
    write_atom(Quote, F, Ci, _),
    write_args(0, N, Term, Options, Depth).

% A variable: its name in variable_names/1, if it has one (also when it
% has attributes); else as portray_attribute/2 prints it, if it does
write_var([], Pr, Var, Ci, Co) :- !,
    write_unnamed_var(Pr, Var, Ci, Co).
write_var(VNs, Pr, Var, Ci, Co) :-
    ( dic_get(VNs, Var, Name) ->
        write_atom(false, Name, Ci, Co)
    ; write_unnamed_var(Pr, Var, Ci, Co)
    ).

write_unnamed_var(true, Var, _, 2'000) :-
    get_attribute(Var, M), % ATTRVARS (DMCAI)
    ( \+ portray_attribute(M, Var) ->
        fail               % portray_attribute might bind variables
    ; true
    ),
    !.
write_unnamed_var(_, Var, Ci, 2'000) :-
    maybe_space(Ci, 2'000),
    displayq(Var).

% (as write_var/5, without portray_attribute/2)
write_tail_var(Var, Options, Co) :-
    Options = options(_,_,_,_,_,VNs),
    ( VNs = dic(_,_,_,_), dic_get(VNs, Var, Name) ->
        write_atom(false, Name, 2'100, Co)
    ; Co = 2'000,
      displayq(Var)
    ).

write_VAR(N, Ci, 2'000) :-
    integer(N), N >= 0, !,
    maybe_space(Ci, 2'000),
    Letter is N mod 26 + 0'A,
    put_code(Letter),
    (   N>=26 ->
        Rest is N//26, displayq(Rest)
    ;   true
    ).
write_VAR(Atom, Ci, Co) :-
    atom(Atom), !,
    '$atom_mode'(Atom, Co),
    maybe_space(Ci, Co),
    display(Atom).
%% Added the case in which the name is a string. MH
write_VAR(String, Ci, Co) :-
    nonvar(String),
    % This type test is incomplete!
    String = [X|_],
    integer(X),
    atom_codes(Atom,String), !,
    '$atom_mode'(Atom, Co),
    maybe_space(Ci, Co),
    display(Atom).

write_atom(false, Atom, Ci, Co) :-
    '$atom_mode'(Atom, Co),
    maybe_space(Ci, Co),
    display(Atom).
write_atom(true, Atom, Ci, Co) :-
    '$atom_mode'(Atom, Co),
    maybe_space(Ci, Co),
    displayq(Atom).
write_atom(pattern_syntax, Atom, Ci, Co) :-
    ( solo_outside_pattern_syntax(Atom) ->
        Co = 2'001,
        maybe_space(Ci, Co),
        put_code(0'''), display(Atom), put_code(0''')
    ; write_atom(true, Atom, Ci, Co)
    ).

% Atom is one character beyond ASCII that reads as an atom by itself
% (a symbol, or an identifier character that does not start one, e.g.
% '·'), written unquoted by displayq/1, and not in Pattern_Syntax (PIP
% 0112, 4.2.1)
solo_outside_pattern_syntax(Atom) :-
    atom(Atom),
    atom_length(Atom, 1),
    atom_codes(Atom, [C]),
    C > 0x7F,
    code_class(C, K),
    ( K =:= 5 ; K =:= 6 ), !,
    '$atom_mode'(Atom, M),
    M =\= 1, % (else displayq/1 quotes it)
    \+ code_type(C, pattern_syntax).


%   write_args(DoneSoFar, Arity, Term, Options, Depth)
%   writes the remaining arguments of a Term with Arity arguments
%   all told in SynStyle, LexStyle, given that DoneSoFar have already been written.

write_args(0, _, _, Options, Depth) :-
    Options = options(_,_,_,_,Limit,_),
    Depth >= Limit, !,
    put_code(0'(), display(...),    put_code(0')).
write_args(N, N, _, _, _) :- !,
    put_code(0')).
write_args(I, N, Term, Options, Depth) :-
    write_sep(I),
    J is I+1,
    arg(J, Term, A),
    write_out(A, Options, 999, 0, Depth, '(', 2'100, _),
    write_args(J, N, Term, Options, Depth).

write_sep(0) :- !, put_code(0'().
write_sep(_) :- put_code(0',).



%   write_tail(Tail, Options, Depth)
%   writes the tail of a list given Options, Depth.

write_tail(Var, Options, _) :-                  %  |var]
    var(Var), !,
    put_code(0'|),
    write_tail_var(Var, Options, _),
    put_code(0']).
write_tail([], _, _) :- !,                      %  ]
    put_code(0']).
write_tail(_, Options, Depth) :-
    Options = options(_,_,_,_,Limit,_),
    Depth >= Limit, !,
    put_code(0'|),
    display(...),
    put_code(0']).
write_tail([Head|Tail], Options, Depth) :- !, %  ,Head tail
    put_code(0',),
    write_out(Head, Options, 999, 0, Depth, '(', 2'100, _),
    Depth1 is Depth+1,
    write_tail(Tail, Options, Depth1).
write_tail(Other, Options, Depth) :-    %  |junk]
    put_code(0'|),
    write_out(Other, Options, 999, 0, Depth, '(', 2'100, _),
    put_code(0']).

write_string_tail(Var, Options, _, Co) :-
    var(Var), !,
    put_code(0'"),
    put_code(0'|),
    put_code(0'|),
    write_tail_var(Var, Options, Co).
write_string_tail([], _, _, 2'100) :- !,
    put_code(0'").
write_string_tail(_, Options, Depth, 2'010) :-
    Options = options(_,_,_,_,Limit,_),
    Depth >= Limit, !,
    put_code(0'"),  % end string with '"'
    put_code(0'|),
    put_code(0'|),
    display(...).
write_string_tail(Str, Options, Depth, Co) :-
    printable_unit(Str, Unit, Tail), !,
    put_string_codes(Unit),
    Depth1 is Depth+1,
    write_string_tail(Tail, Options, Depth1, Co).
write_string_tail(Other, Options, Depth, Co) :-
    put_code(0'"),  % end string with '"'
    put_code(0'|),
    put_code(0'|),
    write_out(Other, Options, 999, 0, Depth, '(', 2'100, Co).

% Name is an opening bracket beyond ASCII and its closing one (PIP 0112)
bracket_pair(Name, Open, Close) :-
    atom_length(Name, 2),
    atom_codes(Name, [Open, Close]),
    Open > 0x7F,
    '$rune_punct'(Open, 1, Close).

put_string_codes([]).
put_string_codes([C|Cs]) :- put_string_code(C), put_string_codes(Cs).

put_string_code(0'") :- !, display('""').
put_string_code(0'\\) :- !, display('\\\\').
put_string_code(C) :- put_code(C).

:- export(write_attribute/1).
%% --- DTM: Note: if portray_attribute use some indexing (==) with 
%% the variable, then portray_attribute could misbehave when printing on toplevel.
write_attribute(Var) :-
    get_attribute(Var, Attr),
    ( \+ portray_attribute(Attr, Var) ->
        % portray_attribute might bind variables
        displayq( Attr )
    ; true
    ).

% portraying clauses

:- pred prettyvars(?Term): term
    # "Similar to @tt{numbervars(Term,0,_)}, except that singleton
 variables in @var{Term} are unified with @tt{'$VAR'('_')}, so that when the
 resulting term is output with a write option @tt{numbervars(true)}, in the
 place of singleton variables @tt{_} is written. This predicate is used by
 @pred{portray_clause/2}.".

prettyvars(Term) :-
    collect_vars(Term, Vars0, []),
    keysort(Vars0, Vars),
    pretty_vars(Vars, 0).

collect_vars(Var, Vs, Vs0) :-
    var(Var), !, Vs=[Var-[]|Vs0].
collect_vars([X|Xs], Vs, Vs0) :- !,
    collect_vars(X, Vs, Vs1),
    collect_vars(Xs, Vs1, Vs0).
collect_vars(X, Vs, Vs0) :-
    functor(X, _, A),
    collect_vars_(0, A, X, Vs, Vs0).

collect_vars_(A, A, _, Vs, Vs0) :- !, Vs=Vs0.
collect_vars_(A0, A, X, Vs, Vs0) :-
    A1 is A0+1,
    arg(A1, X, X1),
    collect_vars(X1, Vs, Vs1),
    collect_vars_(A1, A, X, Vs1, Vs0).

pretty_vars([], _).
pretty_vars([X,Y|Xs], N0) :-
    X==Y, !,
    X='$VAR'(N0)-[],
    N is N0+1,
    pretty_vars_(Xs, X, N).
pretty_vars(['$VAR'('_')-[]|Xs], N0) :-
    pretty_vars(Xs, N0).

pretty_vars_([X|Xs], Y, N0) :-
    X==Y, !,
    pretty_vars_(Xs, Y, N0).
pretty_vars_(Xs, _, N0) :-
    pretty_vars(Xs, N0).

% % % (fluid vars version)
% prettyvars(Term) :-
%     call(( vars :: accum(Vars0), collect_vars(Term) )),
%     keysort(Vars0, Vars),
%     pretty_vars(Vars, 0).
% 
% {
% :- fluid vars :: accum.
% collect_vars(Var) :-
%     var(Var), !, vars.add(Var-[]).
% collect_vars([X|Xs]) :- !,
%     collect_vars(X),
%     collect_vars(Xs).
% collect_vars(X) :-
%     functor(X, _, A),
%     collect_vars_(0, A, X).
% 
% collect_vars_(A, A, _) :- !.
% collect_vars_(A0, A, X) :-
%     A1 is A0+1,
%     arg(A1, X, X1),
%     collect_vars(X1),
%     collect_vars_(A1, A, X).
% }.

% % (dcg version)
%
% collect_vars(Var) -->
%     {var(Var)}, !, [Var-[]].
% collect_vars([X|Xs]) --> !,
%     collect_vars(X),
%     collect_vars(Xs).
% collect_vars(X) -->
%     {functor(X, _, A)},
%     collect_vars_(0, A, X).
% 
% collect_vars_(A, A, _) --> !.
% collect_vars_(A0, A, X) -->
%     {A1 is A0+1},
%     {arg(A1, X, X1)},
%     collect_vars(X1),
%     collect_vars_(A1, A, X).

:- pred portray_clause(?Clause): term
    # "Behaves like @tt{current_output(S), portray_clause(S,Term)}.". 

% This must be careful not to bind any variables in Clause.
portray_clause(Clause) :-
    prettyvars(Clause),
    portray_clause1(Clause),
    fail.
portray_clause(_).

:- pred portray_clause(@Stream, ?Clause): stream * term
    # "Outputs the clause @var{Clause} onto @var{Stream}, pretty printing
 its variables and using indentation, including a period at the end. This
 predicate is used by @tt{listing/0}.". 

portray_clause(Stream, Clause) :-
    write_to(Stream, portray_clause, Clause, portray_clause/2-1).

portray_clause1(:-(Command)) :-
    functor(Command, Key, 1),
    current_op(_, fx, Key), !,
    arg(1, Command, Body),
    'list clauses'(Body, :-(Key), 4, Co),
    write_fullstop(Co).
portray_clause1((Pred:-Body)) :- !,
    write_out(Pred, options(true,false,true,false,1000000,[]), 1199, 1200, -1, '(', 2'100, Ci), % writeq
    (   Body=true -> write_fullstop(Ci)
    ;   'list clauses'(Body, 0, 4, Co),
        write_fullstop(Co)
    ).
portray_clause1('-->'(Pred, Body)) :- !,
    write_out(Pred, options(true,false,true,false,1000000,[]), 1199, 1200, -1, '(', 2'100, _), % writeq
    'list clauses'(Body, 2, 4, Co),
    write_fullstop(Co).
portray_clause1(Pred) :-
    write_out(Pred, options(true,false,true,false,1000000,[]), 1200, 0, -1, '(', 2'100, Ci), % writeq
    write_fullstop(Ci).

write_fullstop(Ci) :-
    maybe_space(Ci, 2'010),
    put_code(0'.), nl.


'list clauses'((A,B), L, D, Co) :- !,
    'list clauses'(A, L, D, _),
    'list clauses'(B, 1, D, Co).
'list clauses'((A;B), L, D, 2'100) :- !,
    'list magic'(L, D),
    'list disj 1'(A, 3, D),
    'list disj 2'(B, D).
'list clauses'((A->B), L, D, 2'100) :- !,
    'list magic'(L, D),
    E is D+2,
    'list clauses'(A, 3, E, _),
    E2 is D+4,
    'list clauses'(B, 5, E2, _),
    nl, tab(D),
    put_code(0')).
'list clauses'(!, 0, _, 2'100) :- !,
    display(' :- !').
'list clauses'(!, 1, _, 2'100) :- !,
    display(', !').
'list clauses'(!, 2, _, 2'100) :- !,
    display(' --> !').
'list clauses'(Goal, L, D, Co) :-
    'list magic'(L, D),
    write_out(Goal, options(true,false,true,false,1000000,[]), 999, 0, -1, '(', 2'100, Co). % writeq


'list magic'(0, D) :-
    display(' :-'),
    nl, tab(D).
'list magic'(1, D) :-
    put_code(0',),
    nl, tab(D).
'list magic'(2, D) :-
    display(' -->'),
    nl, tab(D).
'list magic'(3, _) :-
    display('( ').
'list magic'(4, _) :-
    display('; ').
'list magic'(5, D) :-
    display(' ->'),
    nl, tab(D).
'list magic'(:-(Key), D) :-
    display(':- '),
    displayq(Key),
    nl, tab(D).

'list disj 2'((A;B), D) :- !,
    'list disj 1'(A, 4, D),
    'list disj 2'(B, D).
'list disj 2'(Conj, D) :-
    'list disj 1'(Conj, 4, D),
    put_code(0')).

'list disj 1'((A->B), L, D) :- !,
    E is D+2,
    'list clauses'(A, L, E, _),
    E2 is D+4,
    'list clauses'(B, 5, E2, _),
    nl, tab(D).
'list disj 1'(A, L, D) :-
    E is D+2,
    'list clauses'(A, L, E, _),
    nl, tab(D).

:- pred numbervars(?Term, +N, ?M): term * int * term => term * int * int 
    # "Unifies each of the variables in term @var{Term} with a term
 of the form @tt{'$VAR'(I)} where @tt{I} is an integer from @var{N}
 onwards. @var{M} is unified with the last integer used plus 1. If the
 resulting term is output with a write option @tt{numbervars(true)}, in
 the place of the variables in the original term will be printed a
 variable name consisting of a capital letter possibly followed by an
 integer. When @var{N} is 0 you will get the variable names A, B, ...,
 Z, A1, B1, etc.".

% It's too expensive to support cyclic structures.
numbervars(X, N0, N) :-
    ( integer(N0) ->
        numbervars1(X, N0, N)
    ; var(N0) ->
        throw(error(instantiation_error, numbervars/3-2))
    ; throw(error(type_error(integer, N0), numbervars/3-2))
    ).

numbervars1(X, N0, N) :- var(X), !, X='$VAR'(N0), N is N0+1.
numbervars1(X, N0, N) :- atomic(X), !, N0=N.
numbervars1([X|Xs], N0, N) :- !,
    numbervars1(X, N0, N1),
    numbervars1(Xs, N1, N).
numbervars1(X, N0, N) :-
    functor(X, _, A),
    numbervars1_(0, A, X, N0, N).

numbervars1_(A, A, _, N0, N) :- !, N0=N.
numbervars1_(A0, A, X, N0, N) :-
    A1 is A0+1,
    arg(A1, X, X1),
    numbervars1(X1, N0, N1),
    numbervars1_(A1, A, X, N1, N).
