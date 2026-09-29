:- module(format_to_string, [format_to_string/3], [assertions, isomodes]).

:- doc(title, "Formatted output to a string").

:- doc(author, "Jose F. Morales").

:- doc(module, "Compatibility module: @pred{format_to_string/3} is
   @pred{format:format_to_string/3}.  New code should import it from
   @lib{format}.").

% NOTE: this delegates with a clause rather than with
%   :- reexport(library(format), [format_to_string/3]).  A module
%   cannot reexport a predicate that has its own name: clients' calls
%   still resolve to format_to_string:format_to_string/3, which then
%   has no clauses, and fail at run time with an existence_error.

:- use_module(library(format), [format_to_string/3, format_control/1]).

:- pred format_to_string(Format, Arguments, String)
   : (format_control(Format), list(Arguments)) => string(String)
   # "Print @var{Arguments} onto current string @var{String} according
      to format @var{Format}. This predicate is similar to the format/2,
      but the result is stored in a string.".

format_to_string(Format, Args, String) :-
    format:format_to_string(Format, Args, String).
