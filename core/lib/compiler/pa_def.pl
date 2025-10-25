% (included file)

%! \title Treatment of pa_def (for xsyntax)

:- compilation_fact(optim_pa). % optimize predicate abstractions

% (exported)
% (for pl2wam:parse_body/3 and p_unit/tr_syntax)
:- if(defined(optim_pa)).
% TODO:[oc-merge] see static_predabs in optim-comp
parse_static_pa_def(ShVs, PACode, PA, Id, G) :- !, % TODO: Id unused in pl2wam
    % (emit auxiliary pred for PA code)
    copy_term(ShVs-PACode, PASh-clause(Head,Body)), % rename all vars
    % PASh = [S1,...,Sm]
    functor(Head, F, N), Head =.. [''|Args],                  % Head = F(A1,...,An)
    append(Args, PASh, ArgsFull), FullHead =.. [''|ArgsFull], % FullHead = F(A1,...,An,S1,...,Sm)
    %
    functor(H, F, N), H =.. [''|HArgs],                       % H = F(A1',...,An') (fresh)
    append(HArgs, PASh, HArgsFull), HFull =.. [''|HArgsFull], % HFull = F(A1',...,An',S1,...,Sm)
    Cls = [(FullHead :- Body)], % TODO: allow more than one clause
    %
    % (emit auxiliary pred for PA code)
    pa_internal_name(Id, AuxName),
    HFull =.. [''|HArgsFull],
    PABody =.. [AuxName|HArgsFull],
    PA = '$:'('PAEnv'(ShVs, 'PA'(PASh,H,PABody))),
    ( cyclic_term(ShVs) -> % static recursive PA! (cyclic terms in shared context)
        % Horrible hack: propagate ShVs into PASh, which will
        % instantiate all recursive PA (and their shared context)
        % inside Cls. Then prune those cyclic terms.
        ShVs = PASh,
        prune_recpa_cls(Cls, Cls2)
    ; Cls2 = Cls
    ),
    G = 'hiord_rt:AUXPRED IDIOM'(AuxName,Cls2).
:- else.
parse_static_pa_def(ShVs, PACode, PA, _Id, G) :- !,
    % (PA code is interpreted) % TODO: much slower but needed for interpreted code
    % TODO: wrong! Body is not treated, unlike in "AUXPRED IDIOM"!
    %   E.g., P={_(Q) :- Q={_(X):-X=1}}, P(Q), Q(A)
    %   (See toplevel_pbody/2)
    copy_term(ShVs-PACode, PASh-clause(Head,Body)), % rename all vars
    PA = '$:'('PAEnv'(ShVs, 'PA'(PASh,Head,Body))),
    G = 'basiccontrol:NOP IDIOM'.
:- endif.

% (exported)
parse_static_pa_call(ShVs, PASh, Head, Body, PArgs, X) :-
    ( cyclic_term(ShVs) -> % static recursive PA!
        % (cyclic terms in shared context) Horrible hack: prune cyclic
        % terms from both lists of shared variables and goals
        prune_recpa_list(ShVs, ShVs0),
        prune_recpa_list(PASh, PASh0),
        prune_recpa_g(Head, Head0),
        prune_recpa_g(Body, Body0),
        copy_term(PASh0-Head0-Body0, ShVs0-PArgs-Body2)
    ; copy_term(PASh-Head-Body, ShVs-PArgs-Body2)
    ),
    X = Body2.

prune_recpa_cls([], []).
prune_recpa_cls([(H :- B)|Cls], [(H2 :- B)|Cls2]) :-
    prune_recpa_g(H, H2),
    prune_recpa_cls(Cls, Cls2).

prune_recpa_g(G0, G) :-
    G0 =.. [N|Args0],
    prune_recpa_list(Args0, Args),
    G =.. [N|Args].

prune_recpa_list([], []).
prune_recpa_list([X|Xs], Ys) :-
    nonvar(X), X = '$:'(_), cyclic_term(X),
    !,
    prune_recpa_list(Xs, Ys).
prune_recpa_list([X|Xs], [X|Ys]) :-
    prune_recpa_list(Xs, Ys).

