%:- module(_, [], []).

% This file loads compilation modules required to compile the
% compiler. They will be included statically in the bootstrap.
%
% Included by ciaoc only: every ciaoc of the boot (run with
% --static-comp-modules) loads none from the sources, whose interfaces
% may differ from those of the modules linked in, and build/bin/ciaoc,
% which remakes itself, can compile the modules it runs on.  The car
% extension and the translations of the packages that the engine, ciaoc
% and the builder use.  Other programs (ciaosh, the builder) load them
% from the sources when needed.

% TODO: merge with optim_comp version

:- use_module(library(compiler/nativelink/nativelink__car), []).
:- use_module(library(compiler/emugen/emugen_tr), []).
:- use_module(library(regtypes/regtypes_tr), []).
:- use_module(library(dcg/dcg_tr), []).
:- use_module(library(optparse/optparse_tr), []).
:- use_module(library(xsyntax/xsyntax_tr), []).
:- use_module(library(objtraits/objtraits_tr), []).
:- use_module(library(regexp/regexp_trans), []).

% TODO: really?
:- use_module(library(rtchecks/rtchecks_tr), []).

