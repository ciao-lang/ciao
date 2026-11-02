:- bundle(core).
version('1.26.0').
% Manifest file for Ciao core (engine, compiler, basic libraries,
% extra libraries)
alias_paths([
    core_docsrc = 'doc',
    core_tests = 'tests',
    %
    core_cmds = 'cmds',
    %
%    engine = 'engine',
    %
    rtchecks = 'lib/rtchecks'
]).
% The engine
engine.eng('engine/ciaoengine', []).
