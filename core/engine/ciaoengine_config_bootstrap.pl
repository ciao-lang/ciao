% The engine configuration of the bootstrap: the clauses (compilation facts)
% with which the boot compiles the engine module of each stage (see
% stage_eng_car in builder/sh_boot/autoboot.sh), and so of a promoted
% bootstrap.
:- compilation_fact(has_frozen_segments).
:- compilation_fact(has_tries).
:- compilation_fact(has_freezing_tabling).
:- compilation_fact((has_continuations :- fail)).
:- compilation_fact((has_copying_tabling :- fail)).
