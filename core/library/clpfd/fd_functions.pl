:- module(fd_functions, [fd_function/3], [assertions, modes]).

:- doc(title, "Functions of FD expressions").

:- doc(module, "The functions of FD expressions, other than addition,
   subtraction and multiplication, and the constraints of
   @lib{fd_constraints} that compute them. Shared by the compilation
   and the run-time interpretation of the constraints.").

:- pred fd_function(?E, ?C, ?Args) # "The FD expression @var{E} is the
   value @var{V} of the constraint @tt{@var{C}(@var{V}, ...)}, whose
   other arguments are the values of the expressions @var{Args}.".
fd_function(A // B, 'a=b//c', [A, B]).
fd_function(div(A, B), 'a=div(b,c)', [A, B]).
fd_function(A mod B, 'a=b mod c', [A, B]).
fd_function(A rem B, 'a=b rem c', [A, B]).
fd_function(min(A, B), 'a=min(b,c)', [A, B]).
fd_function(max(A, B), 'a=max(b,c)', [A, B]).
fd_function(abs(A), 'a=abs(b)', [A]).
fd_function(A ^ B, 'a=b^c', [A, B]).
