:- module(fd_arith,
    [
        tdiv_lo/3, tdiv_hi/3, fdiv_lo/3, fdiv_hi/3,
        tdiv_inv_lo/3, tdiv_inv_hi/3, fdiv_inv_lo/3, fdiv_inv_hi/3,
        mod_lo/3, mod_hi/3, rem_lo/3, rem_hi/3,
        min_lo/3, min_hi/3, max_lo/3, max_hi/3,
        abs_lo/2, abs_hi/2,
        pow_lo/3, pow_hi/3,
        root_lo/3, root_hi/3, sroot_lo/3, sroot_hi/3,
        eq_lo/3, eq_hi/3, ne_lo/3, ne_hi/3,
        lt_lo/3, lt_hi/3, le_lo/3, le_hi/3,
        in_lo/3, in_hi/3
    ], [assertions, modes]).

:- doc(title, "Bounds of the functions of FD expressions").

:- doc(module, "Bounds used by the indexicals of @lib{fd_constraints} for
   the functions of FD expressions other than addition, subtraction and
   multiplication. Each predicate takes FD terms and gives a bound (an
   integer, @tt{inf} or @tt{sup}), which is exact when the arguments are
   integers. A lower bound greater than the upper one denotes an empty
   range. A divisor is never 0: the constraints exclude 0 from its
   domain when they are posted.").

:- use_module(library(clpfd/fd_term), [bounds/3, bounds_min/2, bounds_max/2, range/2]).
:- use_module(library(clpfd/fd_range), [intersect/3]).
:- use_module(library(lists), [append/3]).

% ---------------------------------------------------------------------------
% Division (// truncates, div is floored)

:- pred tdiv_lo(+X, +Y, -Lo) # "Lower bound of @tt{@var{X} // @var{Y}}.".
tdiv_lo(X, Y, Lo) :- quotients(trunc, X, Y, Qs), lower(Qs, Lo).

:- pred tdiv_hi(+X, +Y, -Hi) # "Upper bound of @tt{@var{X} // @var{Y}}.".
tdiv_hi(X, Y, Hi) :- quotients(trunc, X, Y, Qs), upper(Qs, Hi).

:- pred fdiv_lo(+X, +Y, -Lo) # "Lower bound of @tt{div(@var{X}, @var{Y})}.".
fdiv_lo(X, Y, Lo) :- quotients(floor, X, Y, Qs), lower(Qs, Lo).

:- pred fdiv_hi(+X, +Y, -Hi) # "Upper bound of @tt{div(@var{X}, @var{Y})}.".
fdiv_hi(X, Y, Hi) :- quotients(floor, X, Y, Qs), upper(Qs, Hi).

:- pred quotients(+K, +X, +Y, -Qs) # "@var{Qs} are the quotients, rounded
   as @var{K} says (@tt{trunc} or @tt{floor}), of the bounds of @var{X}
   by the bounds of the negative and the positive parts of @var{Y},
   among which the extreme quotients are. A quotient of two infinite
   bounds is @tt{undef}.".
quotients(K, X, Y, Qs) :-
    bounds(X, X1, X2),
    bounds(Y, Y1, Y2),
    nonzero_ends(Y1, Y2, Ds),
    quotients_(Ds, K, X1, X2, Qs).

quotients_([], _, _, _, []).
quotients_([D|Ds], K, X1, X2, [Q1, Q2|Qs]) :-
    quot(K, X1, D, Q1),
    quot(K, X2, D, Q2),
    quotients_(Ds, K, X1, X2, Qs).

:- pred nonzero_ends(+Y1, +Y2, -Ds) # "@var{Ds} are the ends of the
   negative and the positive parts of the range @var{Y1}..@var{Y2}.".
nonzero_ends(Y1, Y2, Ds) :-
    ( lt(Y1, 0) -> bmin(Y2, -1, N2), Ds = [Y1, N2|Ds1] ; Ds = Ds1 ),
    ( lt(0, Y2) -> bmax(Y1, 1, P1), Ds1 = [P1, Y2] ; Ds1 = [] ).

:- pred quot(+K, +N, +D, -Q) # "@var{Q} is the quotient of the bounds
   @var{N} and @var{D} (not 0), rounded as @var{K} says, or
   @tt{undef}.".
quot(K, N, D, Q) :- integer(N), integer(D), !,
    ( K = trunc -> Q is N // D ; Q is (N - N mod D) // D ).
quot(K, N, D, Q) :- integer(N), !,
    ( K = floor, ( N > 0, D == inf ; N < 0, D == sup ) -> Q = -1 ; Q = 0 ).
quot(_, N, D, Q) :- integer(D), !,
    ( N == sup, D > 0 -> Q = sup
    ; N == inf, D < 0 -> Q = sup
    ; Q = inf
    ).
quot(_, _, _, undef).

:- pred tdiv_inv_lo(+Z, +Y, -Lo) # "Lower bound of the @var{X} with
   @tt{@var{X} // @var{Y}} in @var{Z}, if @var{Y} is an integer
   (@tt{inf} otherwise).".
tdiv_inv_lo(Z, Y, Lo) :-
    ( integer_term(Y, C) -> bounds(Z, Z1, Z2), tdiv_inv(C, Z1, Z2, Lo, _)
    ; Lo = inf
    ).

:- pred tdiv_inv_hi(+Z, +Y, -Hi) # "Upper bound of the @var{X} with
   @tt{@var{X} // @var{Y}} in @var{Z}, if @var{Y} is an integer
   (@tt{sup} otherwise).".
tdiv_inv_hi(Z, Y, Hi) :-
    ( integer_term(Y, C) -> bounds(Z, Z1, Z2), tdiv_inv(C, Z1, Z2, _, Hi)
    ; Hi = sup
    ).

:- pred tdiv_inv(+C, +Z1, +Z2, -Lo, -Hi) # "@var{Lo}..@var{Hi} are the
   @var{X} with @tt{@var{X} // @var{C}} in @var{Z1}..@var{Z2}.".
tdiv_inv(C, Z1, Z2, Lo, Hi) :- C > 0, !,
    ( Z1 == inf -> Lo = inf ; Z1 > 0 -> Lo is Z1*C ; Lo is Z1*C - (C-1) ),
    ( Z2 == sup -> Hi = sup ; Z2 < 0 -> Hi is Z2*C ; Hi is Z2*C + C - 1 ).
tdiv_inv(C, Z1, Z2, Lo, Hi) :-
    D is -C,
    bneg(Z2, W1),
    bneg(Z1, W2),
    tdiv_inv(D, W1, W2, Lo, Hi).

:- pred fdiv_inv_lo(+Z, +Y, -Lo) # "Lower bound of the @var{X} with
   @tt{div(@var{X}, @var{Y})} in @var{Z}, if @var{Y} is an integer
   (@tt{inf} otherwise).".
fdiv_inv_lo(Z, Y, Lo) :-
    ( integer_term(Y, C) -> bounds(Z, Z1, Z2), fdiv_inv(C, Z1, Z2, Lo, _)
    ; Lo = inf
    ).

:- pred fdiv_inv_hi(+Z, +Y, -Hi) # "Upper bound of the @var{X} with
   @tt{div(@var{X}, @var{Y})} in @var{Z}, if @var{Y} is an integer
   (@tt{sup} otherwise).".
fdiv_inv_hi(Z, Y, Hi) :-
    ( integer_term(Y, C) -> bounds(Z, Z1, Z2), fdiv_inv(C, Z1, Z2, _, Hi)
    ; Hi = sup
    ).

:- pred fdiv_inv(+C, +Z1, +Z2, -Lo, -Hi) # "@var{Lo}..@var{Hi} are the
   @var{X} with @tt{div(@var{X}, @var{C})} in @var{Z1}..@var{Z2}.".
fdiv_inv(C, Z1, Z2, Lo, Hi) :- C > 0, !,
    ( Z1 == inf -> Lo = inf ; Lo is Z1*C ),
    ( Z2 == sup -> Hi = sup ; Hi is Z2*C + C - 1 ).
fdiv_inv(C, Z1, Z2, Lo, Hi) :-
    ( Z2 == sup -> Lo = inf ; Lo is Z2*C + C + 1 ),
    ( Z1 == inf -> Hi = sup ; Hi is Z1*C ).

% ---------------------------------------------------------------------------
% Remainders (mod is floored, with the sign of the divisor; rem is
% truncated, with the sign of the dividend)

:- pred mod_lo(+X, +Y, -Lo) # "Lower bound of @tt{@var{X} mod @var{Y}}.".
mod_lo(X, Y, Lo) :-
    bounds(X, X1, X2), bounds(Y, Y1, Y2),
    ( X1 == X2, Y1 == Y2 -> Lo is X1 mod Y1
    ; ( Y1 == inf -> L0 = inf ; Y1 < 0 -> L0 is Y1 + 1 ; L0 = 0 ),
      ( lt(Y2, 0), \+ lt(0, X2) -> bmax(L0, X1, Lo) ; Lo = L0 )
    ).

:- pred mod_hi(+X, +Y, -Hi) # "Upper bound of @tt{@var{X} mod @var{Y}}.".
mod_hi(X, Y, Hi) :-
    bounds(X, X1, X2), bounds(Y, Y1, Y2),
    ( X1 == X2, Y1 == Y2 -> Hi is X1 mod Y1
    ; ( Y2 == sup -> H0 = sup ; Y2 > 0 -> H0 is Y2 - 1 ; H0 = 0 ),
      ( lt(0, Y1), \+ lt(X1, 0) -> bmin(H0, X2, Hi) ; Hi = H0 )
    ).

:- pred rem_lo(+X, +Y, -Lo) # "Lower bound of @tt{@var{X} rem @var{Y}}.".
rem_lo(X, Y, Lo) :-
    bounds(X, X1, X2), bounds(Y, Y1, Y2),
    ( X1 == X2, Y1 == Y2 -> Lo is X1 rem Y1
    ; lt(X1, 0) -> rem_max(Y1, Y2, M), bneg(M, NM), bmax(NM, X1, Lo)
    ; Lo = 0
    ).

:- pred rem_hi(+X, +Y, -Hi) # "Upper bound of @tt{@var{X} rem @var{Y}}.".
rem_hi(X, Y, Hi) :-
    bounds(X, X1, X2), bounds(Y, Y1, Y2),
    ( X1 == X2, Y1 == Y2 -> Hi is X1 rem Y1
    ; lt(0, X2) -> rem_max(Y1, Y2, M), bmin(M, X2, Hi)
    ; Hi = 0
    ).

:- pred rem_max(+Y1, +Y2, -M) # "@var{M} is the greatest absolute value
   of a remainder by a value in @var{Y1}..@var{Y2}.".
rem_max(Y1, Y2, M) :-
    babs(Y1, A1), babs(Y2, A2),
    bounds_max([A1, A2], A),
    ( A == sup -> M = sup ; M is A - 1 ).

% ---------------------------------------------------------------------------
% min/2, max/2, abs/1

:- pred min_lo(+X, +Y, -Lo) # "Lower bound of @tt{min(@var{X}, @var{Y})}.".
min_lo(X, Y, Lo) :- bounds(X, X1, _), bounds(Y, Y1, _), bounds_min([X1, Y1], Lo).

:- pred min_hi(+X, +Y, -Hi) # "Upper bound of @tt{min(@var{X}, @var{Y})}.".
min_hi(X, Y, Hi) :- bounds(X, _, X2), bounds(Y, _, Y2), bounds_min([X2, Y2], Hi).

:- pred max_lo(+X, +Y, -Lo) # "Lower bound of @tt{max(@var{X}, @var{Y})}.".
max_lo(X, Y, Lo) :- bounds(X, X1, _), bounds(Y, Y1, _), bounds_max([X1, Y1], Lo).

:- pred max_hi(+X, +Y, -Hi) # "Upper bound of @tt{max(@var{X}, @var{Y})}.".
max_hi(X, Y, Hi) :- bounds(X, _, X2), bounds(Y, _, Y2), bounds_max([X2, Y2], Hi).

:- pred abs_lo(+X, -Lo) # "Lower bound of @tt{abs(@var{X})}.".
abs_lo(X, Lo) :-
    bounds(X, X1, X2),
    ( \+ lt(X1, 0) -> Lo = X1
    ; \+ lt(0, X2) -> Lo is -X2
    ; Lo = 0
    ).

:- pred abs_hi(+X, -Hi) # "Upper bound of @tt{abs(@var{X})}.".
abs_hi(X, Hi) :-
    bounds(X, X1, X2),
    babs(X1, A1), babs(X2, A2),
    bounds_max([A1, A2], Hi).

% ---------------------------------------------------------------------------
% Powers

:- pred pow_lo(+X, +Y, -Lo) # "Lower bound of @tt{@var{X} ^ @var{Y}}.".
pow_lo(X, Y, Lo) :- powers(X, Y, Ps), lower(Ps, Lo).

:- pred pow_hi(+X, +Y, -Hi) # "Upper bound of @tt{@var{X} ^ @var{Y}}.".
pow_hi(X, Y, Hi) :- powers(X, Y, Ps), upper(Ps, Hi).

:- pred powers(+X, +Y, -Ps) # "@var{Ps} are values of
   @tt{@var{X} ^ @var{Y}} among which the extreme ones are. A negative
   exponent gives an integer only for a base of 1 or -1.".
powers(X, Y, Ps) :-
    bounds(X, X1, X2),
    bounds(Y, Y1, Y2),
    ( X1 == X2, Y1 == Y2 ->
        ( int_pow(X1, Y1, P) -> Ps = [P] ; Ps = [] )
    ; base_candidates(X1, X2, Xs),
      ( lt(Y2, 0) -> Ps0 = []
      ; bmax(Y1, 0, A),
        exponent_candidates(A, Y2, Es),
        powers_(Xs, Es, Ps0)
      ),
      ( lt(Y1, 0) -> bmin(Y2, -1, B), neg_powers(X1, X2, Y1, B, Ps1)
      ; Ps1 = []
      ),
      append(Ps0, Ps1, Ps)
    ).

:- pred int_pow(+X, +Y, -P) # "@var{P} is the integer
   @tt{@var{X} ^ @var{Y}}; fails if there is none.".
int_pow(X, Y, P) :- Y >= 0, !, P is X^Y.
int_pow(1, _, 1).
int_pow(-1, Y, P) :- ( Y mod 2 =:= 0 -> P = 1 ; P = -1 ).

:- pred base_candidates(+X1, +X2, -Xs) # "@var{Xs} are the bounds of the
   base and the values 0, 1 and -1 between them.".
base_candidates(X1, X2, Xs) :-
    in_range_list([0, 1, -1], X1, X2, Ms),
    Xs = [X1, X2|Ms].

:- pred exponent_candidates(+A, +B, -Es) # "@var{Es} are the bounds of
   the range @var{A}..@var{B} of non-negative exponents and the values
   next to them, for both parities.".
exponent_candidates(A, B, Es) :-
    ( lt(A, B) -> A1 is A + 1, Es0 = [A, A1] ; Es0 = [A] ),
    ( B == sup -> Es = [sup|Es0]
    ; B > A -> B1 is B - 1, Es = [B, B1|Es0]
    ; Es = Es0
    ).

powers_([], _, []).
powers_([X|Xs], Es, Ps) :-
    powers_x(Es, X, Ps, Ps1),
    powers_(Xs, Es, Ps1).

powers_x([], _, Ps, Ps).
powers_x([E|Es], X, Ps0, Ps) :-
    bound_pow(X, E, Ps0, Ps1),
    powers_x(Es, X, Ps1, Ps).

:- pred bound_pow(+X, +E, ?Ps0, ?Ps) # "@var{Ps0} has, followed by
   @var{Ps}, the values of @tt{@var{X} ^ @var{E}} for the bounds @var{X}
   and @var{E} (non-negative), two if the sign is not known.".
bound_pow(_, 0, [1|Ps], Ps) :- !.
bound_pow(X, sup, Ps0, Ps) :- !,
    ( X == sup -> Ps0 = [sup|Ps]
    ; X == inf -> Ps0 = [inf, sup|Ps]
    ; X =:= 0 -> Ps0 = [0|Ps]
    ; X =:= 1 -> Ps0 = [1|Ps]
    ; X =:= -1 -> Ps0 = [-1, 1|Ps]
    ; X > 1 -> Ps0 = [sup|Ps]
    ; Ps0 = [inf, sup|Ps]
    ).
bound_pow(X, E, Ps0, Ps) :-
    ( X == sup -> Ps0 = [sup|Ps]
    ; X == inf -> ( E mod 2 =:= 0 -> Ps0 = [sup|Ps] ; Ps0 = [inf|Ps] )
    ; abs(X) =< 1 -> P is X^E, Ps0 = [P|Ps]
    ; E > 4096 -> ( X > 0 -> Ps0 = [sup|Ps]
                  ; E mod 2 =:= 0 -> Ps0 = [sup|Ps]
                  ; Ps0 = [inf|Ps]
                  )
    ; P is X^E, Ps0 = [P|Ps]
    ).

:- pred neg_powers(+X1, +X2, +E1, +E2, -Ps) # "@var{Ps} are the integer
   values of @tt{X ^ E} for X in @var{X1}..@var{X2} and E in
   @var{E1}..@var{E2}, negative.".
neg_powers(X1, X2, E1, E2, Ps) :-
    ( in_range(1, X1, X2) -> Ps = [1|Ps1] ; Ps = Ps1 ),
    ( in_range(-1, X1, X2) ->
        ( E1 == E2 -> int_pow(-1, E1, P), Ps1 = [P] ; Ps1 = [-1, 1] )
    ; Ps1 = []
    ).

:- pred root_lo(+Z, +N, -Lo) # "The least non-negative X with
   @tt{X ^ @var{N}} at least the lower bound of @var{Z} (@var{N} an
   integer greater than 1).".
root_lo(Z, N, Lo) :-
    bounds(Z, Z1, _),
    ( lt(Z1, 0) -> V = 0 ; V = Z1 ),
    ceil_root(V, N, Lo).

:- pred root_hi(+Z, +N, -Hi) # "The greatest non-negative X with
   @tt{X ^ @var{N}} at most the upper bound of @var{Z} (@var{N} an
   integer greater than 1), or -1 if there is none.".
root_hi(Z, N, Hi) :-
    bounds(Z, _, Z2),
    ( Z2 == sup -> Hi = sup
    ; Z2 < 0 -> Hi = -1
    ; floor_root(Z2, N, Hi)
    ).

:- pred sroot_lo(+Z, +N, -Lo) # "The least X with @tt{X ^ @var{N}} at
   least the lower bound of @var{Z} (@var{N} odd, greater than 1).".
sroot_lo(Z, N, Lo) :-
    bounds(Z, Z1, _),
    ( Z1 == inf -> Lo = inf
    ; Z1 >= 0 -> ceil_root(Z1, N, Lo)
    ; V is -Z1, floor_root(V, N, R), Lo is -R
    ).

:- pred sroot_hi(+Z, +N, -Hi) # "The greatest X with @tt{X ^ @var{N}}
   at most the upper bound of @var{Z} (@var{N} odd, greater than 1).".
sroot_hi(Z, N, Hi) :-
    bounds(Z, _, Z2),
    ( Z2 == sup -> Hi = sup
    ; Z2 >= 0 -> floor_root(Z2, N, Hi)
    ; V is -Z2, ceil_root(V, N, R), Hi is -R
    ).

:- pred floor_root(+V, +N, -R) # "@var{R} is the integer part of the
   @var{N}-th root of the non-negative integer @var{V}.".
floor_root(V, _, R) :- V < 2, !, R = V.
floor_root(V, N, R) :-
    root_above(V, N, 2, H),
    L is H // 2,
    root_search(V, N, L, H, R).

:- pred root_above(+V, +N, +H0, -H) # "@var{H} is the first power of 2
   from @var{H0} whose @var{N}-th power exceeds @var{V}.".
root_above(V, N, H0, H) :-
    ( H0^N > V -> H = H0 ; H1 is H0*2, root_above(V, N, H1, H) ).

:- pred root_search(+V, +N, +L, +H, -R) # "@var{R} is the root, with
   @tt{@var{L}^@var{N} =< @var{V} < @var{H}^@var{N}}.".
root_search(V, N, L, H, R) :-
    ( H - L =< 1 -> R = L
    ; M is (L + H) // 2,
      ( M^N =< V -> root_search(V, N, M, H, R) ; root_search(V, N, L, M, R) )
    ).

:- pred ceil_root(+V, +N, -R) # "@var{R} is the least integer whose
   @var{N}-th power is at least the non-negative integer @var{V}.".
ceil_root(V, N, R) :-
    floor_root(V, N, F),
    ( F^N =:= V -> R = F ; R is F + 1 ).

% ---------------------------------------------------------------------------
% Reification: the bounds of the truth value (0 or 1) of a relation, 1
% if the domains entail it and 0 if they exclude it

:- pred eq_lo(+A, +C, -Lo) # "Lower bound of the truth of
   @tt{@var{A} #= @var{C}}.".
eq_lo(A, C, Lo) :- ( eq_entailed(A, C) -> Lo = 1 ; Lo = 0 ).

:- pred eq_hi(+A, +C, -Hi) # "Upper bound of the truth of
   @tt{@var{A} #= @var{C}}.".
eq_hi(A, C, Hi) :- ( disjoint(A, C) -> Hi = 0 ; Hi = 1 ).

:- pred ne_lo(+A, +C, -Lo) # "Lower bound of the truth of
   @tt{@var{A} #\\\\= @var{C}}.".
ne_lo(A, C, Lo) :- ( disjoint(A, C) -> Lo = 1 ; Lo = 0 ).

:- pred ne_hi(+A, +C, -Hi) # "Upper bound of the truth of
   @tt{@var{A} #\\\\= @var{C}}.".
ne_hi(A, C, Hi) :- ( eq_entailed(A, C) -> Hi = 0 ; Hi = 1 ).

:- pred lt_lo(+A, +C, -Lo) # "Lower bound of the truth of
   @tt{@var{A} #< @var{C}}.".
lt_lo(A, C, Lo) :-
    bounds(A, _, A2), bounds(C, C1, _),
    ( lt(A2, C1) -> Lo = 1 ; Lo = 0 ).

:- pred lt_hi(+A, +C, -Hi) # "Upper bound of the truth of
   @tt{@var{A} #< @var{C}}.".
lt_hi(A, C, Hi) :-
    bounds(A, A1, _), bounds(C, _, C2),
    ( lt(A1, C2) -> Hi = 1 ; Hi = 0 ).

:- pred le_lo(+A, +C, -Lo) # "Lower bound of the truth of
   @tt{@var{A} #=< @var{C}}.".
le_lo(A, C, Lo) :-
    bounds(A, _, A2), bounds(C, C1, _),
    ( lt(C1, A2) -> Lo = 0 ; Lo = 1 ).

:- pred le_hi(+A, +C, -Hi) # "Upper bound of the truth of
   @tt{@var{A} #=< @var{C}}.".
le_hi(A, C, Hi) :-
    bounds(A, A1, _), bounds(C, _, C2),
    ( lt(C2, A1) -> Hi = 0 ; Hi = 1 ).

:- pred in_lo(+A, +R, -Lo) # "Lower bound of the truth of @var{A} being
   in the range @var{R}.".
in_lo(A, R, Lo) :-
    range(A, RA),
    ( intersect(RA, R, I), I == RA -> Lo = 1 ; Lo = 0 ).

:- pred in_hi(+A, +R, -Hi) # "Upper bound of the truth of @var{A} being
   in the range @var{R}.".
in_hi(A, R, Hi) :-
    range(A, RA),
    ( intersect(RA, R, _) -> Hi = 1 ; Hi = 0 ).

:- pred eq_entailed(+A, +C) # "@var{A} and @var{C} are the same
   integer.".
eq_entailed(A, C) :-
    integer_term(A, V),
    integer_term(C, W),
    V =:= W.

:- pred disjoint(+A, +C) # "@var{A} and @var{C} have no common value.".
disjoint(A, C) :-
    range(A, RA),
    range(C, RC),
    \+ intersect(RA, RC, _).

% ---------------------------------------------------------------------------
% Bounds

:- pred lower(+Bs, -Lo) # "@var{Lo} is the smallest of the bounds
   @var{Bs}: @tt{inf} if one is @tt{undef}, @tt{sup} if there are
   none.".
lower(Bs, Lo) :-
    ( Bs = [] -> Lo = sup
    ; member_eq(undef, Bs) -> Lo = inf
    ; bounds_min(Bs, Lo)
    ).

:- pred upper(+Bs, -Hi) # "@var{Hi} is the greatest of the bounds
   @var{Bs}: @tt{sup} if one is @tt{undef}, @tt{inf} if there are
   none.".
upper(Bs, Hi) :-
    ( Bs = [] -> Hi = inf
    ; member_eq(undef, Bs) -> Hi = sup
    ; bounds_max(Bs, Hi)
    ).

:- pred integer_term(+X, -C) # "The FD term @var{X} is the integer
   @var{C}.".
integer_term(X, C) :-
    bounds(X, C, C2),
    C == C2,
    integer(C).

:- pred lt(+B1, +B2) # "The bound @var{B1} is less than @var{B2}.".
lt(B1, B2) :- B1 == B2, !, fail.
lt(inf, _) :- !.
lt(_, sup) :- !.
lt(sup, _) :- !, fail.
lt(_, inf) :- !, fail.
lt(B1, B2) :- B1 < B2.

:- pred bmin(+B1, +B2, -B) # "@var{B} is the smaller of two bounds.".
bmin(B1, B2, B) :- ( lt(B2, B1) -> B = B2 ; B = B1 ).

:- pred bmax(+B1, +B2, -B) # "@var{B} is the greater of two bounds.".
bmax(B1, B2, B) :- ( lt(B1, B2) -> B = B2 ; B = B1 ).

:- pred bneg(+B, -N) # "@var{N} is the opposite of the bound @var{B}.".
bneg(inf, sup) :- !.
bneg(sup, inf) :- !.
bneg(B, N) :- N is -B.

:- pred babs(+B, -A) # "@var{A} is the absolute value of the bound
   @var{B}.".
babs(inf, sup) :- !.
babs(sup, sup) :- !.
babs(B, A) :- A is abs(B).

:- pred in_range(+V, +Lo, +Hi) # "The integer @var{V} is between the
   bounds @var{Lo} and @var{Hi}.".
in_range(V, Lo, Hi) :- \+ lt(V, Lo), \+ lt(Hi, V).

:- pred in_range_list(+Vs, +Lo, +Hi, -Ws) # "@var{Ws} are the elements
   of @var{Vs} between the bounds @var{Lo} and @var{Hi}.".
in_range_list([], _, _, []).
in_range_list([V|Vs], Lo, Hi, Ws) :-
    ( in_range(V, Lo, Hi) -> Ws = [V|Ws1] ; Ws = Ws1 ),
    in_range_list(Vs, Lo, Hi, Ws1).

:- pred member_eq(+X, +L) # "@var{X} is identical to an element of
   @var{L}.".
member_eq(X, [Y|Ys]) :- ( X == Y -> true ; member_eq(X, Ys) ).
