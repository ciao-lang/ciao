% Engine sources of native (freezing) tabling (tab_freeze/).  Included by
% core/engine/ciaoengine_common.pl when the build has has_freezing_tabling.
% It needs eng_frozen, eng_tries and eng_gc, which that file lists before.

:- '$native_include_c_header'('tab_freeze/eng_tabling.h').
:- '$native_include_c_source'('tab_freeze/eng_tabling.c').
