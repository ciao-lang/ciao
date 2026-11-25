:- bundle(builder).
version('1.26.0'). % (same as 'core')
depends([core]).
alias_paths([ciaobld = 'src']).
%
cmd('ciao_builder', [main='cmds/ciao_builder']).
cmd('ciao_publish', [main='cmds/ciao_publish']).
%
lib('src').
test_dir('tests').
%
manual('ciao_builder', [main='doc/SETTINGS.pl']).

