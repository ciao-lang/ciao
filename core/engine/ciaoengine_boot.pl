:- module(ciaoengine_boot, [], []).

% The root of the boot archive: an empty module, what it uses (with no
% packages) is what every executable needs to start.  ciaoc --archive
% links it as the bytecode archive ciaoengine.boot, in the directory of
% the engine, shared by its configurations (see include_archive() in
% eng_start.c).
