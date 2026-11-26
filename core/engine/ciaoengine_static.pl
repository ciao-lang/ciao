:- module(ciaoengine_static, [], [assertions, library(compiler/emugen)]).

%! \title The Ciao Engine (static version)
%  \author Ciao developers
%
%  \copyright (C) 2003-2026 The Ciao Development Team

% The engine of ciaoengine.pl, linked statically against the C system
% libraries and the foreign code of some modules (experimental, see
% the item static_engine in core/Manifest/engine.hooks.pl)

:- include(engine(ciaoengine_common)).
:- engine_stubmain('eng_main.c').

:- engine_opts([
  % TODO: Uses bootstrap ciaoc (see carmaker.pl) -- allow configuration here
  add_stat_libs, % link statically against C system libraries
  static_mods([library(random),
           library(sockets),
           library(sha1),
           library(concurrency)]) % link statically against foreign code
]).
