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

% Optional: the other files that a task writes besides its target (see
% run_and_check/3 in fsmemo_rt). A change in any of them is a change of
% the task's result, which its target alone may not show: e.g., lpdoc
% writes a section to a file of its own and only names it in the target.
:- multifile 'fsmemo.extra_targets'/2.
:- discontiguous 'fsmemo.extra_targets'/2.

% Optional: called when the result of a task is up to date and thus
% reused instead of being computed again (e.g., to report again what
% was reported when it was computed).
:- multifile 'fsmemo.reuse'/1.
:- discontiguous 'fsmemo.reuse'/1.
