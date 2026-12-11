% (included by test_include.pl, with a test at the same lines)
:- export(b/1).
:- test b(X) => (X = 2) # "At the same lines as the test of a/1.".
b(2).
