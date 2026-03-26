:- module(ciaoengine, [], [assertions, library(compiler/emugen)]).

%! \title The Ciao Engine
%  \author Ciao developers
%
%  \copyright (C) 1996-2002 CLIP group
%  \copyright (C) 2003-2026 The Ciao Development Team

% NOTE: See ciaoengine_doc.pl and internals manual for documentation

:- include(engine(ciaoengine_common)).
:- engine_stubmain('eng_main.c').

