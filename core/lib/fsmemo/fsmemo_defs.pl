:- multifile 'fsmemo.key'/2.
:- discontiguous 'fsmemo.key'/2.

:- multifile 'fsmemo.deps'/2.
:- discontiguous 'fsmemo.deps'/2.

:- multifile 'fsmemo.run'/1.
:- discontiguous 'fsmemo.run'/1.

% Optional: where the last-run time of a task is recorded (see
% run_stamp_filename/3 in fsmemo_rt). Without it the stamp sits beside
% the target, which is not always a good place: a target may be a file
% that gets published or installed.
:- multifile 'fsmemo.stamp'/2.
:- discontiguous 'fsmemo.stamp'/2.
