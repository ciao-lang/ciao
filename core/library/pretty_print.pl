:- module(pretty_print, [], [assertions, regtypes, fsyntax]).

:- doc(title,"A simple pretty-printer for Ciao programs").
:- doc(author, "The Ciao Development Team").

:- doc(module,"This library module writes out to standard output a
   clause or a list of clauses.").

%% :- doc(bug,"1. Bodies that finish with an operator can not be read in.
%%     E.g., foo(X) :- X='?' is written foo(X) :- X= ?.
%%     Should be foo(X) :- X= ? .").

:- doc(bug , "2.- If the priority of and operator, &/1 or &/2, is
   redefined with lower priority than :-/2 or ./1, the written term is
   incorrect because it does not include parenthesis to make Ciao
   associate and operator first." ).

%% -----------------------------------------------------------------------

:- use_module(library(operators)).
:- use_module(library(vndict)).
:- use_module(library(streams)).
:- use_module(library(write)).

%% -----------------------------------------------------------------------

:- doc(doinclude,clauses/1).

%% :- typedef clauses ::= [] ; [clause|clauses] ; clause .
:- regtype clauses/1.

clauses := [].
clauses := [~clause|~clauses].
clauses := ~clause.

:- doc(doinclude,clause/1).

%% :- typedef clause ::= clterm ; ^((clterm,any)) .
:- regtype clause/1.

clause := ~clterm.
clause := ^((~clterm,~term)).

:- doc(doinclude,clterm/1).

%% :- typedef clterm ::= ^clause(goal,body) ; ^directive(body)
%%                  ; ^((goal:-body)) ; goal .
:- regtype clterm/1.

clterm := clause(~cgoal,~body).
clterm := directive(~body).
clterm := (~cgoal :- ~body).
clterm := ~cgoal.

:- doc(doinclude,body/1).
:- doc(body/1,"A well formed body, including cge expressions and
   &-concurrent expressions. The atomic goals may or may not have
   a key in the form @tt{^(goal:any)}, and may or may not be
   module qualified, but if they are it has to be in the form
   @tt{^(^(moddesc:goal):any)}.").

:- regtype body(X)
    # "@var{X} is a printable body.".

body(X):- body(X).

:- doc(doinclude,flag/1).
:- doc(flag/1, "A keyword to control output: @tt{ask/1} flags whether
   to output @em{asks} or @em{whens}; @tt{nl/1} whether to separate
   clauses with a blank line or not; @tt{comment_true/1} wheter to
   display true/1 information as comments or not.").

:- regtype flag(X)
    # "@var{X} is a flag for the pretty-printer.".
flag(ask(A)):- ok_ans(A).
flag(nl(B)):- ok_ans(B).
flag(comment_true(A)):- ok_ans(A).
flag(base_indent(N)) :- nnegint(N).

:- regtype ok_ans(X)
    # "@var{X} is an answer for yes/no questions.".
ok_ans(yes).
ok_ans(no).

% options from flags
curr_opts(L,opts(A,B,C,D)):- opts(L,no,A,no,B,no,C,0,D).

opts([],A,A,B,B,C,C,D,D).
opts([X|Xs],A0,A,B0,B,C0,C,D0,D):-
    opt(X,A0,A1,B0,B1,C0,C1,D0,D1),
    opts(Xs,A1,A,B1,B,C1,C,D1,D).

opt(ask(A), _,A, B,B, C,C, D,D):- ok_ans(A).
opt(nl(B), A,A, _,B, C,C, D,D):- ok_ans(B).
opt(comment_true(C), A,A, B,B, _,C, D,D):- ok_ans(C).
opt(base_indent(D), A,A, B,B, C,C, _,D):- integer(D), D >= 0.

%% -----------------------------------------------------------------------

:- export(pretty_print/2).
:- pred pretty_print(Cls,Flags) : clauses * list(flag)
    # "Prints each clause in the list @var{Cls} after numbering its
      variables.".

pretty_print(Cls,Flags):-
    pretty_print(Cls,Flags,_NoDict).

:- export(pretty_print/3).
:- pred pretty_print(Cls,Flags,Ds) : clauses * list(flag) * varnamedict
    # "Prints each clause in the list @var{Cls} after using the 
      corresponding variable names dictionary in @var{Ds} to
      name its variables.".

pretty_print(Cls,Flags,Ds):-
    current_output(CO),
    pretty_print(CO,Cls,Flags,Ds).

:- export(pretty_print/4). % same with a stream
pretty_print(S,Cls,Flags,Ds):-
    curr_opts(Flags,Opts),
    pretty_printK(S,Cls,Ds,Opts).

pretty_printK(_,[],_Ds,_Opts):- !.
pretty_printK(S,[(Cl,_)|T],[D|Ds],Opts) :- !,
    \+ \+ pretty_print0(S,Cl,D,Opts),
    pretty_printK(S,T,Ds,Opts).
pretty_printK(S,[Cl|T],[D|Ds],Opts) :- !,
    \+ \+ pretty_print0(S,Cl,D,Opts),
    pretty_printK(S,T,Ds,Opts).
pretty_printK(S,(Cl,_),D,Opts) :- !,
    \+ \+ pretty_print0(S,Cl,D,Opts).
pretty_printK(S,Cl,D,Opts) :- 
    \+ \+ pretty_print0(S,Cl,D,Opts).

pretty_print0(S,Cl,D,Opts):- var(D), !,
    numbervars(Cl,0,_),
    pp(Cl,Opts,S),
    nl(S),
    separator(Opts,S).
pretty_print0(S,Cl,D,Opts):-
    rename(Cl,D),
    pp(Cl,Opts,S),
    nl(S),
    separator(Opts,S).

separator(opts(_,yes,_,_),S) :- !, nl(S).
separator(_,_).

pp(directive(D),Opts,S):- !,
    ppi(Opts,S),
    write(S,':- '), 
    writeq(S,D),
    write(S,'.').
pp((H :- B),Opts,S):- !,
    pp(clause(H,B),Opts,S).
pp(clause(H,true),Opts,S):- !,
    ppi(Opts,S),
    writeq(S,H),
    write(S,'.').
pp(clause(H,!),Opts,S):- !,
    ppi(Opts,S),
    writeq(S,H),
    write(S,' :- !.').
pp(clause(H,B),Opts,S):- !,
    ppi(Opts,S),
    writeq(S,H),
    write(S,' :-'),
    indent_tab(Opts,Tab),
    nl_tab(S,Tab), ppb(B,Tab,Opts,S),
    write(S,'.').
pp(H,Opts,S):-
    pp(clause(H,true),Opts,S).

indent_tab(opts(_,_,_,Base),Tab) :- Tab is Base+4.

% Support for comment_true(yes): print true/1 as comments, add new
%   true/0 if needed to make parseable.  Assume that conjunctions
%   nested from right to left.
ppb((A,B),Tab,Opts,S) :- A=true(_), Opts=opts(_,_,yes,_), !, % (comment_true(yes))
    write(S, '% '), ppg(A,Tab,Opts,S),
    nl_tab(S,Tab), ppb(B,Tab,Opts,S).
ppb(A,Tab,Opts,S) :- A=true(_), Opts=opts(_,_,yes,_), !, % (comment_true(yes))
    ppb((A,true),Tab,Opts,S).
%
ppb((A,B),Tab,Opts,S) :- !,
    ppb(A,Tab,Opts,S),
    write(S,','),
    nl_tab(S,Tab), ppb(B,Tab,Opts,S).
ppb('&'(A,B),Tab,Opts,S) :- !,
    ppc(A,Tab,Opts,S),
    write(S,' &'),
    nl_tab(S,Tab), ppc(B,Tab,Opts,S).
% ppb('&>'(A,B),Tab,Opts,S) :- !,
%       ppc(A,Tab,Opts,S),
%       write(S,' &> '),
%       ppb(B,0,Opts,S).
% ppb('<&'(A),Tab,Opts,S) :- !,
%       ppc(A,Tab,Opts,S),
%       write(S,' <&').
ppb(('&'(A)),Tab,Opts,S) :- !,
    ppb(A,Tab,Opts,S),
    write(S,' &').
ppb(true(B),Tab,Opts,S) :- B=(_,_), !, % (special case)
    NTab2 is Tab+4,
    write(S,'true(('),
    nl_tab(S,NTab2), ppb(B,NTab2,Opts,S),
    nl_tab(S,Tab), write(S,'))').
ppb(true(B),Tab,Opts,S) :- B=(_;_), !, % (special case)
    NTab2 is Tab+4,
    write(S,'true('),
    nl_tab(S,NTab2), ppb(B,NTab2,Opts,S),
    nl_tab(S,Tab), write(S,')').
% ppb(true(B),Tab,Opts,S) :- !,
%     NTab2 is Tab+4,
%     write(S,'true('),
%     nl_tab(S,NTab2), ppc(B,NTab2,Opts,S),
%     nl_tab(S,Tab), write(S,')').
ppb((A->B;C),Tab,Opts,S) :- !,
    NTab1 is Tab+2,
    NTab2 is Tab+4,
    write(S,'( '),
    ppb(A,NTab1,Opts,S),
    write(S,' ->'),
    nl_tab(S,NTab2), ppb(B,NTab2,Opts,S),
    nl_tab(S,Tab), write(S,'; '),
    ppb(C,NTab1,Opts,S),
    nl_tab(S,Tab), write(S,')').
ppb((A->B),Tab,Opts,S) :- !,
    NTab1 is Tab+2,
    NTab2 is Tab+4,
    write(S,'( '),
    ppb(A,NTab1,Opts,S),
    write(S,' ->'),
    nl_tab(S,NTab2), ppb(B,NTab2,Opts,S),
    nl_tab(S,Tab), write(S,')').
ppb((A;B),Tab,Opts,S) :- !,
    write(S,'( '),
    ppd((A;B),Tab,Opts,S),
    nl_tab(S,Tab), write(S,')').
ppb('=>'(A,B),Tab,Opts,S) :- !,
    write(S,'( '),
    NTab is Tab+2,
    ppb(A,NTab,Opts,S),
    nl_tab(S,Tab), write(S,'=>'),
    nl_tab(S,NTab), ppb(B,NTab,Opts,S),
    nl_tab(S,Tab), write(S,')').
ppb(A,Tab,Opts,S) :-
    ppg(A,Tab,Opts,S).

ppd((A;B),Tab,Opts,S) :- !,
    NTab is Tab+2,
    ppb(A,NTab,Opts,S),
    nl_tab(S,Tab), write(S,'; '),
    ppd(B,Tab,Opts,S).
ppd(A,Tab,Opts,S) :-
    NTab is Tab+2,
    ppb(A,NTab,Opts,S).

ppc('&'(A,B),Tab,Opts,S) :- !,
    ppc(A,Tab,Opts,S),
    write(S,' &'),
    nl_tab(S,Tab), ppc(B,Tab,Opts,S).
% ppc('&>'(A,B),Tab,Opts,S) :- !,
%       ppc(A,Tab,Opts,S),
%       write(S,' &> '),
%       ppb(B,0,Opts,S).
% ppc('<&'(A),Tab,Opts,S) :- !,
%       ppc(A,Tab,Opts,S),
%       write(S,' <&').
ppc(X,Tab,Opts,S) :- X = (_,_), !,
    % functor(X,F,2), ( F=',' ; F='=>' ; F=';' ; F='->' ), !,
    % for the rest, '(' is written by ppb itself:
    NTab is Tab+2,
    write(S,'( '),
    ppb(X,NTab,Opts,S),
    write(S,' )').
ppc(A,Tab,Opts,S) :-
    ppb(A,Tab,Opts,S).

% when/2 to a guarded ask
ppg(when(A,B),Tab,opts(yes,_,_,_),S) :- !,
    ppb((ask(A)->B),Tab,ask,S),
    write(S,' & ').
% complex-ask with an &
ppg(ask(A,B),_Tab,opts(yes,_,_,_),S) :- !,
    writeq(S,ask(A,B)),
    write(S,' & ').
% simple or qualified atomic goal
ppg(A,_Tab,_Opts,S) :-
    functor(A,F,_),
    current_op(X,_,F),
    current_op(Y,_,','),
    X >= Y, !,
    write(S,'( '), writeq(S,A), write(S,' )').
ppg(A,_Tab,_Opts,S) :-
    writeq(S,A).

nl_tab(S,Tab) :- nl(S), tab(S,Tab).

ppi(opts(_,_,_,Base),S) :- tab(S,Base).
