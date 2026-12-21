:- module(_, [], [assertions, nativeprops]).

:- doc(title, "Tests for arithmetic.pl").

:- use_module(engine(io_basic), [display/2, nl/1]).
:- use_module(library(between), [between/3]).
:- use_module(engine(exceptions), [catch/3]).

% ---------------------------------------------------------------------------
% Bignums (eng_bignum.c)

:- export(mult_overflow/0).
:- test mult_overflow + not_fails
   # "(1<<N)*(1<<(S-N)) is 1<<S for all 0 =< N =< S =< 64 (overflow of
      small integer products)".
mult_overflow :-
    \+ ( between(0, 64, Size),
         Good is 1 << Size,
         between(0, Size, N),
         X is (1 << N)*(1 << (Size-N)),
         X \== Good ).

% Unify bignums with bignum literals in compiled clauses (get_large,
% unify_large, etc.). In BC_SCALE==2 the length in the functor of a
% bignum in bytecode may be larger than that of the same bignum on the
% heap (see bn_scale_bc32() and bc_eq_blob()).

:- export(bn_unify/0).
:- test bn_unify + not_fails
   # "Unification of bignums with bignum literals in clauses".
bn_unify :-
    X1 = 100000000000000000000, X1 = 100000000000000000000,
    X2 is 10^20, X2 = 100000000000000000000,
    X3 is -(10^20), X3 = -100000000000000000000,
    X4 is 2^61, X4 = 2305843009213693952, % bc64 1 (not small)
    X5 is 2^130, X5 = 1361129467683753853853498429727072845824,
    \+ (X6 is 10^20+1, X6 = 100000000000000000000),
    bn_key(X2, big), bn_key(X3, nbig), % (first-argument indexing)
    bn_arg(f(X2)).

bn_key(1, small).
bn_key(100000000000000000000, big).
bn_key(a, atom).
bn_key(-100000000000000000000, nbig).

bn_arg(f(100000000000000000000)).

% In BC_SCALE==2, bytecode bignums must be canonized with bn_canonize()
% (otherwise =:= and indexing may not work)
:- export(bn_canonize/0).
:- test bn_canonize + not_fails
   # "A bignum literal of the bytecode in an arithmetic comparison".
bn_canonize :-
    0 \/ 0x10000000000000000 =:= 0x10000000000000000.

% This division gave wrong results in the 64-bit port: uint16_t*uint16_t
% is promoted to a 32-bit int, uint32_t*uint32_t is not (fixed with a
% cast to bignum_t).
:- export(bn_div/0).
:- test bn_div + not_fails
   # "A // B and A mod B of bignums: B*(A // B) + A mod B =:= A".
bn_div :-
    A = 0x40000000000000000000,
    \+ ( between(0, 31, N),
         B is 0x8000000000000000 \/ (1<<N),
         \+ bn_div_(A, B) ).

bn_div_(A, B) :-
    C is A // B, R is A mod B, J is B*C+R,
    ( J =:= A -> true
    ; display(user_error, bn_div_failed(A, B)), nl(user_error),
      fail
    ).

:- export(bn_same_operand/0).
:- test bn_same_operand + not_fails
   # "Both operands are the same (negative) bignum".
bn_same_operand :-
    X = -194425897251484375,
    Y is X - 1 + 1, % (same value, another bignum)
    S is X*X, S =:= Y*Y, S > 0,
    S =:= 37801429522044759444963140869140625,
    Z = -10000000000000000000000000000000,
    Z*Z =:= 100000000000000000000000000000000000000000000000000000000000000,
    X // X =:= 1, X rem X =:= 0, X mod X =:= 0.

% (GitHub #77: the bignum was rounded once per word)
:- export(bignum_to_float/1).
:- test bignum_to_float(X) => (X == 1.6615349947311452e35)
   + (not_fails, no_exception)
   # "float/1 of a bignum is the nearest float".
bignum_to_float(X) :- X is float(166153499473114502559719956244594689).

:- export(bignum_to_float_ties/0).
:- test bignum_to_float_ties + not_fails
   # "float/1 of a bignum halfway between two floats rounds to the even
      one, also negative; one more unit below rounds up".
bignum_to_float_ties :-
    % (^ of integers is an integer, ** a float)
    % (2^53+1)*2^20: halfway between 2^73 and (2^53+2)*2^20, to 2^73
    X1 is float((2^53+1)*2^20), X1 =:= 2.0**73,
    X2 is float(-(2^53+1)*2^20), X2 =:= -(2.0**73),
    % (2^53+3)*2^20: halfway, to the even (2^53+4)*2^20
    X3 is float((2^53+3)*2^20), X3 =:= (2.0**53+4)*2.0**20,
    % (2^53+1)*2^80+1: above halfway, rounds up
    X4 is float((2^53+1)*2^80+1), X4 =:= (2.0**53+2)*2.0**80.

% ---------------------------------------------------------------------------
% Floats

:- export(float_compare/0).
:- test float_compare + not_fails
   # "0.0 and -0.0: equal in arithmetic, different in the standard order".
float_compare :-
    % (in term_compare.c, compare_aux())
    compare(A, 0.0, 0.0), compare(B, -0.0, 0.0), compare(C, 0.0, -0.0),
    (A,B,C) = (=,<,>),
    % Note that 0.0 == -0.0 is TRUE in C.
    0.0 =:= -0.0,
    \+ 0.0 == -0.0.

:- export(float_to_int/0).
:- test float_to_int + not_fails
   # "floor/1, ceiling/1, round/1, integer/1 and truncate/1 of floats".
float_to_int :-
    \+ ( ftoi(A, R), \+ ftoi_(A, R) ).

ftoi_(A, R) :-
    S = i(Bf,Bc,Br,Bi,Bt),
    Bf is floor(A),
    Bc is ceiling(A),
    Br is round(A),
    Bi is integer(A), % (alias for truncate/1)
    Bt is truncate(A),
    ( R = S -> true
    ; display(user_error, ftoi_failed(A, R, S)), nl(user_error),
      fail
    ).

% ftoi(F, i(Floor,Ceiling,Round,Integer,Truncate))
ftoi(-7.8, i(-8,-7,-8,-7,-7)).
ftoi(-7.5, i(-8,-7,-7,-7,-7)). % (round/1 rounds halves up, as ISO)
ftoi(-7.2, i(-8,-7,-7,-7,-7)).
ftoi(-7.0, i(-7,-7,-7,-7,-7)).
ftoi(-0.0, i( 0, 0, 0, 0, 0)).
ftoi( 0.0, i( 0, 0, 0, 0, 0)).
ftoi( 7.0, i( 7, 7, 7, 7, 7)).
ftoi( 7.2, i( 7, 8, 7, 7, 7)).
ftoi( 7.5, i( 7, 8, 8, 7, 7)).
ftoi( 7.8, i( 7, 8, 8, 7, 7)).

% ---------------------------------------------------------------------------
% Constants (pi/0 is in the iso_tests bundle)

:- export(constants/0).
:- test constants + (not_fails, no_exception) # "e/0 and epsilon/0".
constants :-
    E is e, E == 2.718281828459045, 1.0 =:= log(e), E =:= exp(1),
    Eps is epsilon, Eps == 2.220446049250313e-16,
    1.0+epsilon > 1.0, 1.0+epsilon/2 =:= 1.0,
    X = e, 5.43656365691809 =:= 2*X. % (also at run time)

% ---------------------------------------------------------------------------
% Errors are those of is/2, not of the internal predicates

:- export(error_context/0).
:- test error_context + (not_fails, no_exception)
   # "Errors in the arguments of functions: their context is is/2".
error_context :-
    ctx(sin(a)), ctx(tan(a)), ctx(asin(a)), ctx(acos(a)), ctx(atan(a,1)),
    ctx(atan2(a,1)), ctx(a^2), ctx(div(a,2)), ctx(max(a,1)), ctx(min(a,1)),
    ctx(xor(a,1)).

ctx(E) :-
    catch(_ is E, error(Err, Ctx), true),
    Err == type_error(evaluable, a/0), Ctx == 'arithmetic:is'/2-2.
