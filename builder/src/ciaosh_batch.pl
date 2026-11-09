:- module(ciaosh_batch, [], [assertions]).

:- doc(title, "Queries of a ciaosh batch").

:- doc(module, "Loaded with @tt{ciaosh -u} by
   @pred{invoke_ciaosh_batch/2} (see @lib{ciaoc_aux}), which calls each
   query of the batch with @pred{batch_query/2}.").

:- use_module(library(errhandle), [default_error_message/1]).
:- use_module(engine(messages_basic), [message/2]).

:- export(batch_query/2).
:- meta_predicate batch_query(goal, ?).
:- pred batch_query(Q, Q0) # "Call @var{Q} (once); halt with status 1 if
   it throws or fails (ciaosh alone reports it and goes on with the next
   query).  @var{Q0} is @var{Q} as written, for the message.".

batch_query(Q, Q0) :-
    ( catch(Q, E, (default_error_message(E), halt(1))) -> true
    ; message(error, ['Query failed: ', ~~(Q0)]),
      halt(1)
    ).
