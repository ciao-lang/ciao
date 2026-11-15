% The engine configuration a PROMOTED BOOTSTRAP must be generated with: the
% clauses (compilation facts) that core/engine/ciaoengine_config_auto.pl must
% contain when `ciao boot-promote' runs.
:- compilation_fact(has_frozen_segments).
:- compilation_fact(has_tries).
:- compilation_fact(has_freezing_tabling).
:- compilation_fact((has_continuations :- fail)).
:- compilation_fact((has_copying_tabling :- fail)).
