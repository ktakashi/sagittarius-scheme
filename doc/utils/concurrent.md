[§2] (util concurrent) - Concurrency utilities {#concurrent}
-------------

###### [!Library] `(util concurrent)` 

This library provides high level concurrency APIs.

Using low level thread and mutex sometimes causes dead lock or incomprehensible
code. This library provides frameworks of common use cases. This library is
built on top of SRFI-18.

### [§3] Future

###### [!Library] `(util concurrent future)` 

A sub library of `(util concurrent)`. This library provides
future related APIs.

A future is an object that has a task which is a thunk and will be executed
in future. In this implementation, future is an interface and its execution
is depending on the sub class. The default implementation this library
provides uses a thread per future. If users don't have to manage number
of threads, then using this is sufficient.

```scheme
(import (rnrs) (util concurrent))

;; creates 5 futures
(define futures
  (map (lambda (i) (future (* i i))) '(1 2 3 4 5)))

;; wait and retrieve the results
(map future-get futures)
```
=> ``(1 4 9 16 25)``

###### [!Record] `<future>` 

The interface of all futures.

###### [!Function] `future?`  _obj_

Returns #t if given _obj_ is a future object, otherwise #f.

###### [!Macro] `future`  _expr_ _..._
###### [!Macro] `future`  _(class_ _record)expr_ _..._

Creates a future which executes _expr_. The type of the
returning future is _record_.

The first form is equivalent with the following:
`(future (class <simple-future>) _expr ..._)`

###### [!Function] `future-get`  _future_

Retrieves the result of the given _future_.

This procedure waits if the execution of the _future_ isn't finished yet.


###### [!Function] `future-cancel`  _future_

Cancels the execution of _future_.

This procedure atomically transitions the given _future_ to the
`terminated` state when cancellation is still possible.

If cancellation succeeds then this procedure returns `#t`, otherwise `#f`.

For a running task, changing the state to `terminated` does not
automatically stop the underlying thread unless the implementation
provides a canceller.

NOTE: once this procedure succeeds, then calling `future-get` with
_future_ raises a `&future-terminated`.

```scheme
(import (rnrs) (util concurrent))

(define f (make-executor-future (lambda () 'done)))
(future-cancel f)
(future-get f)
```
=> ``&future-terminated``


###### [!Function] `future-done?`  _future_

Returns #t if given execution of _future_ is finished, otherwise #f.

###### [!Function] `future-cancelled?`  _future_

Returns #t if given execution of _future_ is terminated by
`future-cancel`, otherwise #f.

###### [!Function] `future-state`  _future_

Returns current state of the given _future_.

The returning state depends on the implementation of _future_.
The base implementation uses the following states:

- `created`: task is not started yet.
- `executing`: task is claimed and currently running.
- `finished`: task completion is published.
- `done`: a caller consumed the completion via `future-get`.
- `terminated`: cancellation succeeded.

State transitions are synchronised under the future mutex:

| Current state | Operation | Next state |
|---------------|-----------|------------|
| `created` | executor claims task | `executing` |
| `created` | `future-cancel` succeeds | `terminated` |
| `executing` | task returns or raises | `finished` |
| `finished` | `future-get` consumes completion | `done` |
| `terminated` | late completion attempt | `terminated` |

Completion publishes result (or exception) before the `finished`
state becomes observable.


###### [!Condition Type] `&future-terminated` 

This type describes when a future is terminated but users try to
retrieve its result.

###### [!Function] `future-terminated?`  _obj_

Returns #t if given _obj_ is object of `&future-terminated`.


###### [!Function] `terminated-future`  _condition_

_condition_ must be a `&future-terminated` condition.

Retrieve terminated future from _condition_.


#### [§4] Simple future

Simple future is a future implementation which executes the task
on a thread immediately.

###### [!Record] `<simple-future>` 

Default `<future>` implementation of this library.

###### [!Function] `simple-future?`  _obj_

Returns #t if given _obj_ is a simple future, otherwise #f.

###### [!Function] `make-simple-future`  _thunk_

Creates a simple future which executes _thunk_.

### [§3] Executor

###### [!Library] `(util concurrent executor)` 

A sub library of `(util concurrent)`. This library provides
executor related APIs.

A executor is an object that executes submitted futures. The idea is taken
from `java.util.concurrent` package. The library provides 2 types
of executors, thread pool executor and fork join executor. The first
one uses thread pool, described below section, and the latter one
just creates a thread per task. The following is an example how to use
the executors:

```scheme
(import (rnrs) (util concurrent))

;; creates executor which uses 5 threads and push all tasks
(define executor 
  (make-thread-pool-executor 5 push-future-handler))

;; creates 10 futures
(define futures 
  (map (lambda (i) 
         (future (class <executor-future>)
           (* i i)))
       '(1 2 3 4 5 6 7 8 9 10)))

;; execute futures
(for-each (lambda (future) (execute-future! executor future)) futures)

;; wait/retrieve the results
(map future-get futures)
```
=> ``(1 4 9 16 25 36 49 64 81 100)``

The thread pool executor with `push-future-handler` waits until the
previous taskes are finished. 

#### [§4] Generic Executor APIs

Executor provided by this library is an extensible. So the most commonly
used procedures are generic.

###### [!Record] `<executor>` 

The interface of executor.

This record only has one field, `state`.


###### [!Function] `executor?`  _obj_

Returns #t if given _obj_ is an executor, otherwise #f.

###### [!Function] `executor-state`  _executor_

Returns `state` field of the _executor_.

The behaviour of the folowing procedures depend on its implementation.

###### [!Function] `executor-available?`  _executor_

Returns #t if the given _executor_ is available, otherwise #f.

###### [!Function] `execute-future!`  _executor_ _future_

Executes given _future_ on _executor_.

###### [!Function] `shutdown-executor!`  _executor_

Shutdowns the given _executor_. 

This procedure may or may not affect the managed futures on the _executor_.


###### [!Function] `executor-submit!`  _executor_ _thunk_

Converts _thunk_ to a future and execute it on given _executor_,
then returns the future. This procedure is defined as follows:

```scheme
(define (executor-submit! e thunk)
  (let ((f (make-executor-future thunk)))
    (execute-future! e f)
    f))
```

#### [§4] Thread pool executor

Thread pool executor uses `(util concurrent thread-pool)` as its
underlying thread managing. So once the threads are created then the
thread holds its environment until the executor is shutdown. In other
words, if a task changes the dynamic environment, then the next task
uses the changed dynamic environment. The following example describes
how dynamic environments works on this executor:

```scheme
(import (rnrs) (util concurrent) (srfi :39))

(define *one* (make-parameter 1))

(define executor (make-thread-pool-executor 1))

(let ((f1 (make-executor-future (lambda () (*one* 2) 1)))
      (f2 (make-executor-future (lambda () (*one*)))))
  (execute-future! executor f1)
  (future-get f1)
  (execute-future! executor f2)
  (future-get f2))
```
=> ``2``

NOTE: parameter objects are thread safe in general, thus if a thread is
created per future, then the parameter `*one*` is initialised with
the initial value `1` during thread creation.

###### [!Record] `<thread-pool-executor>` 

Record type of thread pool executor. This record type inherits
`<executor>`.

###### [!Function] `thread-pool-executor?`  _obj_

Returns #t if given _obj_ is a thread pool executor, otherwise #f.

###### [!Function] `make-thread-pool-executor`  _max-thread_ _:optional_ _reject-handler_

Creates a thread pool executor with thread count _max-thread_.

If optional argument _reject-handler_ is specified, then the specified
handler is used. Otherwise, `abort-rejected-handler` is used.


###### [!Function] `thread-pool-executor-pool-size`  _thread-pool-executor_

Returns number of futures currently executing on the given thread pool
executor.

This number would be greater than the thread count if `push-future-handler`is specified during the executor creation.


###### [!Function] `thread-pool-executor-max-pool-size`  _thread-pool-executor_

Returns number of thread count of the given thread pool executor.


###### [!Function] `thread-pool-executor-available?`  _thread-pool-executor_

Return #t if the number of executing future is less than the number of
thread count.

NOTE: this procedure may return #f even tasks can be pushed to the executor
if `push-future-handler` is specified.


###### [!Function] `thread-pool-executor-execute-future!`  _thread-pool-executor_ _future_

Executes the given _future_ on _thread-pool-executor_.

###### [!Function] `thread-pool-executor-shutdown!`  _thread-pool-executor_

Shutdown the given _thread-pool-executor_.

Builtin reject handlers.

Reject handler is a procedure called when thread pool executor is not
available to decide how the executor should treat the given future.

###### [!Function] `abort-rejected-handler` 

Reject the future and raises `&rejected-execution-error`.

This is the default handler.


###### [!Function] `terminate-oldest-handler` 

Terminates the oldest future.

When this handler is called, the thread which target future is running is
also terminated. Thus the dynamic environment is also reset.


###### [!Function] `wait-finishing-handler`  _wait-retry_

Creats a reject handler which waits until one of the thread
is available.

The _wait-retry_ is a number of retry count. If none of future task
is finished by this counter, then `abort-rejected-handler` is called.


###### [!Function] `push-future-handler` 

Pushes the task to the least used thread.

###### [!Condition Type] `&rejected-execution-error` 

A condition describes when a future is rejected by an executor.

###### [!Function] `rejected-execution-error?`  _obj_

Returns #t if given _obj_ is `&rejected-execution-error` object.
Otherwise #f.

###### [!Function] `rejected-future`  _condition_
###### [!Function] `rejected-executor`  _condition_

_condition_ must be a `&rejected-execution-error` object.

Retrieves the rejected future and executor, respectively.


#### [§4] Fork join executor

Fork join executor is an executor which uses fork join pool as its underlying
thread pool.

###### [!Record] `<fork-join-executor>` 

Record type of fork join executor. This record type inherits
`<executor>`.

###### [!Function] `fork-join-executor?`  _obj_

Returns #t if given _obj_ is a fork join executor, otherwise #f.

###### [!Function] `make-fork-join-executor` 
###### [!Function] `make-fork-join-executor` _parallelism_
###### [!Function] `make-fork-join-executor` _parallelism_ _parameter_

Creates a fork join executor. 

If the second form is used, then it uses the given _parallelism_ as its
parallelism.

If the third form is used, then the _parameter_ must be
`fork-join-pool-parameter` described in below section and the
procedure passes the given _parameter_ to fork join thread pool
creation.

###### [!Function] `fork-join-executor-max-thread-count` _fork-join-executor_

Returns max thread count of the given _fork-join-executor_.

###### [!Function] `fork-join-executor-thread-count` _fork-join-executor_

Returns current active thread count of the given _fork-join-executor_.

###### [!Function] `fork-join-executor-available?` _fork-join-executor_

Returns `#t`, if the underlying thread pool is not shutdown, otherwise `#f`.

###### [!Function] `fork-join-executor-execute-future!`  _fork-join-executor_ _future_

Executes the given _future_ on _fork-join-executor_.


###### [!Function] `fork-join-executor-shutdown!`  _fork-join-executor_

Shutdowns the given _fork-join-executor_. The procedure also shutdowns the
underlying fork join pool.

#### [§4] Executor future

An executor future is an future object which can be used on executor.

###### [!Record] `<executor-future>` 

Record type of `<executor-future>`. This type inherits 
`<future>`.


###### [!Function] `executor-future?`  _obj_

Returns #t if the given _obj_ is an executor future, otherwise #f.

###### [!Function] `make-executor-future`  _thunk_

Creates an executor future object.

### [§3] Thread pool

###### [!Library] `(util concurrent thread-pool)` 

A sub library of `(util concurrent)`. This library provides
thread pool APIs.

Creating a thread is not cheap on Sagittarius. If users want to reuse threads,
then this library can be used.

```scheme
(import (rnrs) (util concurrent))

;; pooling 5 thread
(define thread-pool (make-thread-pool 5))

(for-each (lambda (i) (thread-pool-push-task! thread-pool (lambda () (* i i))))
          '(1 2 3 4 5 6 7 8 9 10))

;; waits until all tasks are done
(thread-pool-wait-all! thread-pool)

;; release thread-pool
(thread-pool-release! thread-pool)
```

###### [!Record type] `<thread-pool>`

Record type of thread pool.

###### [!Function] `thread-pool?` _obj_

Returns `#t` if given _obj_ is a thread-pool, otherwise `#f`.

###### [!Function] `make-thread-pool` _thread-count_ :optional _error-handler_

Creates a thread pool with _thread-count_ of threads. 

If the optional argument _error-handler_ is given, it must be a
procedure which accept one argument, then the procedure is called
when the pushed task raised an error.


###### [!Function] `thread-pool-size` _thread-pool_

Returns number of threads on the given _thread-pool_.

###### [!Function] `thread-pool-push-task!` _thread-pool_ _thunk_

Push the given _thunk_ to least used _thread-pool_'s thread.
And returns the id of the pushed thread. This id can be used to retrive
the actual thread calling `thread-pool-thread` procedure.


###### [!Function] `thread-pool-wait-all!` _thread-pool_

Waits all the tasks pushed into the given _thread-pool_.

The return value of the tasks are discarded.

###### [!Function] `thread-pool-release!` _thread-pool_ :optional _how_

Joins all the thread on the given _thread-pool_.

If optional argument how is specified `terminate`, then the procedure
terminates the thread instead of joining.

NOTE: terminating a thread is very dangerous operation, so don't use casually.


###### [!Function] `thread-pool-thread` _thread-pool_ _id_

Retrieves the pooled thread associated with given _id_ from
given _thread-pool_.

It signals an error if the given _id_ is not a thread id.


###### [!Function] `thread-pool-thread-id`  _thread-pool_ _thread_

Retrieves the pooled thread id associated with given _thread_ from
given _thread-pool_. The procedure takes O(n) where n is number of threads
managed by the _thread-pool_. It might be better to use
`(thread-pool-current-thread-id)` procedure to retrieve thread id from
managed threads.

It signals an error if the given _thread_ is not a managed thread.

NOTE: if the thread is terminated, then the procedure also signals an error.


###### [!Function] `thread-pool-current-thread-id`

Retrieves thread id of current thread. If the current thread is not
a managed thread, then #f is returned.


###### [!Function] `thread-pool-thread-terminate!`  _thread-pool_ _id_

Terminates the pooled thread associated with given _id_ and recreate
a new thread into _thread-pool_.

NTOE: this is a dangerous operation. Don't use it casually.


###### [!Function] `thread-pool-thread-task-running?`  _thread-pool_ _id_

Returns #t if the given _id_ of thread in the _thread-pool_ is 
running. Otherwise #f.


###### [!Library] `(util concurrent fork-join-pool)`

A sub library of `(util concurrent)`. This library provides
fork join pool APIs.

On Sagittarius, fork join pool means work stealing pool. The pool
takes core number of threads and it may creates ephemeral threads
until it reaches the max thread number.

CAVEAT: The implementation increases threads rather quick, which
means it reaches the max thread number very easily if the thread
pool receives large number of tasks. This behaviour may change
in the near future not to make threads too soon.

###### [!Record type] `<fork-join-pool>`

Record type of fork join pool.

###### [!Function] `fork-join-pool?` _obj_

Returns `#t` if the given _obj_ is a fork-join-pool, otherwise `#f`.

###### [!Function] `make-fork-join-pool` _core-threads_ :optional _parameter_

Creates a fork join pool with core thread count of _core-threads_.

If the optional argument _parameter_ is given, then it must be a
fork join pool parameter. The _parameter_ controls creating fork
join pool.

###### [!Function] `fork-join-pool-thread-count` _fork-join-pool_

Returns number of threads currently the given _fork-join-pool_ is having.

###### [!Function] `fork-join-pool-max-threads` _fork-join-pool_

Returns max thread number of the given _fork-join-pool_.

###### [!Function] `fork-join-pool-push-task!` _fork-join-pool_ _thunk_

Pushes the given _thunk_ into the _fork-join-pool_. The _thunk_ will be
executed on the _fork-join-pool_ when there's an available thread.

###### [!Function] `fork-join-pool-wait-all!` _fork-join-pool_ :optional _timeout_

Waits _fork-join-pool_ to finish all tasks. The procedure blocks the
calling thread and may not return if there's a task which hanged.

Optional argument _timeout_ specifies the timeout. It can be either
an integer represents milliseconds or absolute time.

The procedure returns `#t` when all submitted tasks have finished, including
executing tasks and tasks they submit to the same pool. It returns `#f` on
timeout. New submissions after it returns are not covered by this wait.

###### [!Function] `fork-join-pool-shutdown!` _fork-join-pool_

Shutdowns the given _fork-join-pool_.  
This procedure discards all the threads. After this procedure is called,
then the given _fork-join-pool_ is no longer available.

###### [!Function] `fork-join-pool-available?` _fork-join-pool_

Returns `#t` if the given _fork-join-pool_ is available.

### [§3] Shared queues

###### [!Library] `(util concurrent shared-queue)` 

A sub library of `(util concurrent)`. This library provides
shared queue APIs.

A shared queue is a queue whose operations are done atomically.

```scheme
(import (rnrs) (util concurrent) (srfi :18))

(define shared-queue (make-shared-queue))

(define thread 
  (thread-start!
    (make-thread
      (lambda ()
        ;; waits until the queue has an element
        (let ((value (shared-queue-get! shared-queue)))
          (* value value))))))

(shared-queue-put! share-queue 5)

(thread-join! thread)
```
=> ``25``

###### [!Record] `<shared-queue>` 

Record type of shared queue.

###### [!Function] `shared-queue?`  _obj_

Returns #t if given _obj_ is shared queue, otherwise #f.

###### [!Function] `make-shared-queue`  _:optional_ _(max-length_ _-1)_

Creates a shared queue.

If optional argument _max-length_ is 0, then the queue can be used as
synchronised queue. If the value is positive number, then the queue can 
only have specified number of elements. If it overflows, then it waits 
until the number of elements is less than _max-length_.


###### [!Function] `shared-queue-empty?`  _shared-queue_

Returns #t if the number of elements inside of _shared-queue_ is 0.
Otherwise #f.

###### [!Function] `shared-queue-size`  _shared-queue_

Returns the number of elements inside of _shared-queue_.

###### [!Function] `shared-queue-max-length`  _shared-queue_

Returns max length of _shared-queue_.

###### [!Function] `shared-queue-overflows?`  _shared-queue_ _count_

Returns #t if putting _count_ of element into _shared-queue_overflows. Otherwise #f.

###### [!Function] `shared-queue-get!`  _shared-queue_ _:optional_ _(timeout_ _#f)_ _(timeout-val_ _#f)_

Retrieves the first element from _shared-queue_.

If the queue is empty and optional argument _timeout_ is #f, then 
this procedure waits until the queue gets something.

If the optional argument _timeout_ is specified, then the procedure
only waits specified amount of time. _timeout_ can be either integer
or time object defined in SRFI-19. If the queue didn't get any object within
the _timeout_, then _timeout-val_ is returned.


###### [!Function] `shared-queue-put!`  _shared-queue_ _obj_ _:optional_ _(timeout_ _#f)_ _(timeout-val_ _#f)_

Puts _obj_ into _shared-queue_ and returns _obj_.

If the queue has `max-length` and overflows, then it wait until
it's available.

If the optional argument _timeout_ is specified, then the procedure
only waits specified amount of time. _timeout_ can be either integer
or time object defined in SRFI-19. If the queue didn't get any object within
the _timeout_, then _timeout-val_ is returned.


###### [!Function] `shared-queue-remove!`  _shared-queue_ _obj_ _:optional_ _(=_ _equal?)_

Removes the given _obj_ from the _shared-queue_. The procedure
returns #t if _obj_ is removed, otherwise #f.

Optional argument _=_, must be a comparison procedure, specifies how to
compare the element of the _shared-queue_ and given _obj_. Default
value is `equal?`.


###### [!Function] `shared-queue-clear!`  _shared-queue_

Clears all element inside of _shared-queue_.

###### [!Function] `shared-queue-find`  _shared-queue_ _pred_

Finds an elements which satisfies _pred_. This operations locks the
given _shared-queue_.

###### [!Function] `shared-queue-locked?`  _shared-queue_ _:optional_ _(wait?_ _#f)_

Returns #t if the given _shared-queue_ is locked by other thread,
otherwise #f.

If the optional argument _wait?_ is given, then the procedure waits
until the queue is available and returns #f.


### [§3] Actor

###### [!Library] `(util concurrent actor)` 

A sub library of `(util concurrent)`. This library provides
actor model like APIs.

An actor is an object which contains thread, input receiver and output sender.
This is based on the Actor model. Communication between an actor and outside of
the actor can only be done via input receiver or output sender. From here, we
call them channel. The following is a simple bank account example using actor.

```scheme
(import (rnrs) (util concurrent actor) (match))

(define (open-account initial-amount)
  (define balance initial-amount)
  (make-shared-queue-channel-actor
   (lambda (input-receiver output-sender)
     (let loop ()
       (match (input-receiver)
	 (('withdrow how-much)
	  (if (< balance how-much)
	      (output-sender "invalid amount")
	      (begin
		(set! balance (- balance how-much))
		(output-sender (cons how-much balance))))
	  (loop))
	 (('deposite a)
	  (if (negative? a)
	      (output-sender "invalid amount")
	      (begin
		(set! balance (+ balance a))
		(output-sender (cons 0 balance))))
	  (loop))
	 (('close) #t)
	 (else "invalid message"))))))

(define client (open-account 1000))

(actor-send-message! client '(withdrow 100))
(actor-send-message! client '(deposite 100))
(actor-send-message! client '(close))

(actor-receive-message! client) ;; => (100 . 900)
(actor-receive-message! client) ;; => (0 . 1000)
```

###### [!Function] `actor?`  _obj_

Returns #t if the given _obj_ is an actor, otherwise #f.

###### [!Function] `make-shared-queue-channel-actor`  _task_ _:optional_ _start?_
###### [!Function] `make-shared-priority-queue-channel-actor`  _task_ _compare_ _:optional_ _start?_

Creates actors with shared-queue or shared-priority-queue as underlying
channel implementation, respectively.

The positional _start?_ argument defaults to `#t`. Pass `#f` when a lifecycle
or supervisor should start the actor. This existing actor argument remains
positional; the new lifecycle and supervision APIs use keyword options.

If the `make-shared-priority-queue-channel-actor` is used, then the
_compare_ must be a procedure which takes 2 arguments and returns the
comparison result of given 2 arguments. The value should be, -1, 0 or 1.

_task_ must be an procedure accepts 2 argument, _input-receiver_ and
_output-sender_. The procedures' signatures are the followings:
###### [!Callback] `input-receiver`  _:optional_ _timeout_ _timeout-val_
###### [!Callback] `output-sender`  _messge_ _:optional_ _timeout_ _timeout-val_
The _input-receiver_ receives a message from outside of the actor.

The _output-sender_ sends a message _message_ to outside of the actor.

Messages can be sent to an actor via `actor-send-message!`, and be
received from an actor via `actor-receive-message!`.

The optional arguments _timeout_ and _timeout-val_ are given, it shall
behave the same as `shared-queue-get!` or `shared-queue-put!`.


###### [!Function] `actor-send-message!`  _actor_ _message_ _:optional_ _timeout_ _timeout-val_

Sends the given _message_ to the _actor_. The operation may block
the caller thread depending on the underlying channel implementation.

If optional argument _timeout_ and _timeout-val_ are given, it shall
behave the same as `shared-queue-put!`.


###### [!Function] `actor-receive-message!`  _actor_ _:optional_ _timeout_ _timeout-val_

Receives a message from given _actor_. The operation may block the
caller thread depending on the underlying channel implementation.

If optional argument _timeout_ and _timeout-val_ are given, it shall
behave the same as `shared-queue-get!`.


###### [!Function] `actor-running?`  _actor_

Return #t if the given _actor_ is running, otherwise #f.

###### [!Function] `actor-wait!`  _actor_ _:optional_ _timeout_ _timeout-val_

Waits until the given _actor_ is finished.

The optional arguments works the same as `thread-join!`.


###### [!Function] `actor-terminate!`  _actor_

Terminates the given _actor_.

NOTE: This operation is not safe. It is users' responsibility to release
resource if it's needed.

### [§3] Error reporting

The lifecycle and supervisor libraries configure diagnostics for watcher and
subscription-cleanup failures,
supervisor event-handler failures, and secondary child-shutdown failures during
controller failure recovery. Execution failures remain available through
lifecycle outcomes and supervision events; errors raised by public operations
are still raised to their callers.

###### [!Parameter] `*lifecycle-error-reporter*`
###### [!Parameter] `*supervisor-error-reporter*`

Exported by `(util concurrent lifecycle)` and `(util concurrent supervisor)`,
respectively. Each parameter supplies a procedure with signature
`(lambda (who exception context) ...)`.
`who` identifies the reporting operation. `exception` is the original raised
value, including condition data and any runtime-added stack information; it
need not be a condition. `context` is an association list identifying the action
and execution:

- Lifecycle reports: `action` (`watch` or `cleanup`), `lifecycle`,
  `execution-key`, and `outcome`.
- Supervisor event-handler reports: `action` (`event-handler`), `supervisor`,
  and the supervision event fields, including `type`, `supervisor-id`,
  `child-id`, `generation`, and `metadata`. The association-list entries are
  copied before invoking the event handler so mutation cannot erase identity.
- Secondary shutdown reports: `action` (`shutdown`), `supervisor`,
  `supervisor-id`, `child-id`, and the child snapshot fields, including
  `lifecycle` and `generation`.

Each lifecycle or supervisor captures its respective parameter at construction.
`:error-reporter` on `make-lifecycle` or `make-supervisor` overrides it for that
instance. Later parameter changes do not redirect existing instances, even when
reporting occurs on another thread. Derived lifecycle adapters pass their
reporter explicitly to the inherited constructor. The actor adapter uses
`(*lifecycle-error-reporter*)`.

Both parameters default to a reporter that does nothing; no output destination
is assumed. Applications can route diagnostics to a logger, queue, or chosen
port. Constructor overrides and captured defaults must be procedures; invalid
values passed to `make-lifecycle` or `make-supervisor` raise `&assertion`.

Reporters run synchronously on the thread detecting the failure, outside state
locks, and must return promptly. A shared reporter must be thread-safe and must
not invoke synchronous control operations on its own supervisor. Reporters
should not raise: a reporter failure is not swallowed and may abort remaining
diagnostics or stop the event dispatcher. Lifecycle completion and already-run
notifications remain published, subscription cleanup still runs, and controller
failure recovery releases pending callers before reporting secondary errors.

Applications own any ports or other resources used by their reporters and must
keep them available while reporting is possible.

```scheme
(import (rnrs) (sagittarius) (srfi :39 parameters) (util concurrent lifecycle))
(define diagnostics (open-output-string))
(define (log-error who exception context)
  (write (list who exception context) diagnostics))
(define worker
  (parameterize ((*lifecycle-error-reporter* log-error))
    (make-lifecycle (lambda () #t)
                    (lambda (report) (report 'normal) #f)
                    :execution-key 'worker)))
(lifecycle-start! worker)
(lifecycle-watch! worker (lambda (worker outcome) (raise 'watch-failed)))
(get-output-string diagnostics)
```

### [§3] Generic lifecycle

###### [!Library] `(util concurrent lifecycle)`

Manages a single component execution without knowing its component model.
Lifecycle states, immutable outcomes, and completion notification are independent
of actors and supervision. The implementation uses Sagittarius synchronization
and monotonic time facilities.

###### [!Function] `lifecycle?` _obj_
###### [!Function] `lifecycle-state` _lifecycle_
###### [!Function] `lifecycle-outcome` _lifecycle_

`<lifecycle>` and `<lifecycle-outcome>` are opaque record types.
`lifecycle-state` returns `new`, `starting`, `running`, `stopping`, or
`terminated`. The state and termination reason are separate: every completed
execution is `terminated`, whether it succeeded or failed.

`lifecycle-outcome` returns the immutable final outcome, or `#f` before completion.
The first valid completion report wins; later reports cannot overwrite it.

###### [!Function] `lifecycle-outcome?` _obj_
###### [!Function] `lifecycle-outcome-reason` _outcome_
###### [!Function] `lifecycle-outcome-exception` _outcome_
###### [!Function] `lifecycle-outcome-result` _outcome_
###### [!Function] `lifecycle-outcome-timestamp` _outcome_

Reasons are `normal`, `exception`, `shutdown`, `killed`, and `start-failed`.
The exception is the original raised value when available; it need not be a
condition, and conditions may contain runtime stack information. Result defaults
to `#f` when unavailable. Timestamps are exact monotonic microseconds at outcome
publication, not calendar timestamps.

###### [!Function] `lifecycle-start!` _lifecycle_
###### [!Function] `lifecycle-terminate!` _lifecycle_
###### [!Function] `lifecycle-kill!` _lifecycle_

These operations return the lifecycle. Starting transitions `new` through
`starting` to `running`, unless completion has already occurred. A start error
publishes `start-failed` and re-raises the original error. An already-started or
terminated lifecycle cannot start again: a restart requires a new execution and
lifecycle.

Termination requests transition to `stopping`; only observed completion produces
`terminated`. Graceful and forceful termination are optional capabilities.
An unavailable capability raises `&lifecycle-unsupported-operation` without
changing the state. Repeated successful requests are idempotent, and requests
on a terminated lifecycle are no-ops. Requests during `starting` raise
`&lifecycle-state-error`; adapter operations are serialized and must return
promptly. A failed request surfaces its error without inventing an outcome.

###### [!Function] `lifecycle-wait` _lifecycle_ _:key_ _timeout_

Waits for completion and returns the final outcome. `:timeout` is nonnegative
exact integer milliseconds, or `#f` for an indefinite wait (default).
`0` performs a nonblocking check. Timeout returns `#f` without changing state.
Multiple waiters and repeated waits receive the same outcome object.

###### [!Function] `lifecycle-watch!` _lifecycle_ _callback_
###### [!Function] `lifecycle-unwatch!` _lifecycle_ _token_

Registers a `(lambda (lifecycle outcome) ...)` completion callback and returns
an opaque token. Before-completion registrations are notified in registration
order, exactly once unless cancelled. After-completion registration invokes
the callback with the existing outcome before returning.

`lifecycle-unwatch!` returns `#t` when it cancels a callback that has not begun,
and `#f` when that callback already began, completed, or was cancelled. Tokens
from another lifecycle are invalid.

Waiters are signalled before callbacks run. Callbacks execute synchronously
on the reporting or registering thread, outside lifecycle locks, and must return
promptly. Exceptions are passed to the lifecycle's captured error reporter after
all queued notifications run, without suppressing other notifications.
Waiting does not wait for callback execution to finish.

#### [§4] Adapter construction

###### [!function] `make-lifecycle` _start_ _observe_ _:key_ _terminate_ _kill_ _execution-key_ _started?_ _error-reporter_
###### [!Function] `lifecycle-adopt!` _lifecycle_
###### [!Function] `lifecycle-execution-key` _lifecycle_

These lower-level operations are for adapter implementors. Ordinary consumers
use the lifecycle operations above.

- _start_: Zero-argument component startup procedure.
- _observe_: Procedure receiving a completion reporter. It installs completion
  observation before startup and must replay completion when wrapping an
  execution that already ended. It returns `#f` or a zero-argument subscription
  cleanup procedure, called once after completion notifications.
- `:terminate`, `:kill`: Zero-argument request procedures, or `#f` (defaults)
  for unsupported capabilities. They must arrange eventual completion reporting.
- `:execution-key`: Stable, opaque identity of the underlying execution,
  compared by `eq?`; defaults to a fresh identity. Rewrapping the same execution
  must reuse its identity. A new component execution must have a new identity.
  Do not use the supervisor's child ID, which remains stable across restarts.
- `:started?`: Boolean, default `#f`. `#t` adopts an already-started execution
  without calling _start_.
- `:error-reporter`: Diagnostic procedure, default
  `(*lifecycle-error-reporter*)`. See concurrent error reporting above.

The reporter has the signature `(report reason :exception value :result value)`.
It returns `#t` for the first terminal report and `#f` for subsequent reports.
Adapters must release execution resources before reporting completion and must
clean up partially created resources before raising an adapter error.

`lifecycle-adopt!` performs the same observation-only activation as `:started? #t`.
The record type is unsealed for record-based adapters: its inherited constructor
protocol accepts six positional values, _start_, _observe_, _terminate_,
_kill_, _execution-key_, and _error-reporter_. Construct the derived record
before adopting it; never manipulate inherited state fields.

`&lifecycle-error` extends `&error` and carries an operation, available through
`lifecycle-error-operation`. Its subtypes are `&lifecycle-state-error`, with
`lifecycle-state-error-state`, and `&lifecycle-unsupported-operation`. Their
predicates and constructors are exported for adapter use and recovery.

### [§3] Generic supervision

###### [!Library] `(util concurrent supervisor)`

Supervises lifecycle instances only. A private serialized controller processes
completion notifications, not periodic child-state polling. Actor, thread, or
process-specific component operations are not required.

###### [!Function] `make-child-spec` _id_ _lifecycle-factory_ _:key_ _restart-policy_ _shutdown_ _metadata_

Creates an immutable child specification.

- _id_: Stable identifier compared by `equal?`, unique within the supervisor.
  Identifiers must not be mutated.
- _lifecycle-factory_: Zero-argument thunk producing a fresh component and
  lifecycle for every invocation. `new`, `running`, and already-`terminated`
  executions are accepted; startup or shutdown already in progress is rejected.
  Factories must return promptly and clean up resources they create but do not
  successfully return.
- `:restart-policy`: `permanent` (default) triggers recovery after any exit;
  `transient` triggers only after `exception`, `killed`, or `start-failed`;
  `temporary` never triggers automatic recovery or automatic recreation.
- `:shutdown`: Nonnegative exact integer grace-period milliseconds, default `5000`.
- `:metadata`: Application-defined value, default `#f`.

The record type `<child-spec>`, its predicate, and `child-spec-id`,
`child-spec-factory`, `child-spec-restart-policy`, `child-spec-shutdown`, and
`child-spec-metadata` are available for adapter and configuration use.

###### [!Function] `make-supervisor` _children_ _:key_ _strategy_ _max-restarts_ _restart-window_ _event-handler_ _error-reporter_

Creates a stopped supervisor from an ordered proper list of child specifications.
No execution is started by construction.

- `:strategy`: `one-for-one` (default), `one-for-all`, or `rest-for-one`.
- `:max-restarts`: Nonnegative exact integer, default `5`. Initial factory
  invocations are free; every later factory invocation consumes one attempt,
  including failed factories and manual restarts.
- `:restart-window`: Finite positive seconds, default `60`. Attempts in
  `(now - window, now]` count globally, using monotonic time.
- `:event-handler`: Single-argument event callback, or `#f` (default).
- `:error-reporter`: Diagnostic procedure, default
  `(*supervisor-error-reporter*)`. This configures supervisor diagnostics,
  not independently constructed child lifecycles.

Required arguments are positional and options are `:key value` pairs.
Unknown keywords, invalid values, and duplicate IDs raise `&assertion`.

#### [§4] Strategies and restart intensity

Policies decide whether an exit triggers recovery. `one-for-one` replaces that
child alone. `one-for-all` recovers the entire ordered group; `rest-for-one`
recovers the failed child and the suffix after it in specification order.
Manual restarts do not reorder that specification order.

For grouped recovery, enabled members are retired in reverse order before
eligible replacements start in forward order. Non-temporary enabled siblings,
including transient siblings, participate in group recovery. Temporary members
are retired but never automatically recreated. Manually stopped children remain
disabled and are excluded. Simultaneous pending failures are coalesced so that
overlapping groups do not duplicate replacements.

A group is checked against the remaining restart budget before live siblings
are retired. Attempts are recorded when replacement factories are actually
invoked, not before shutdown waits. Independent `one-for-one` failures are
admitted individually.

Exhaustion emits `restart-limit-exceeded` once and disables further restarts
until a complete supervisor shutdown/start cycle. Unaffected live children
continue running. A group that cannot retire an old execution emits
`supervisor-restart-failed`, disables restarts, and records the failure without
starting overlapping replacements.

###### [!Function] `supervisor-start!` _supervisor_
###### [!Function] `supervisor-shutdown!` _supervisor_
###### [!Function] `supervisor-running?` _supervisor_

Start waits for initial attempts in specification order; retries are asynchronous.
Start on a running supervisor is idempotent. After complete shutdown, a new cycle
uses fresh executions and retains increasing child generations.

Shutdown closes restart admission immediately and retires children in reverse
order. It requests graceful termination when supported, waits each configured
grace period, then requests forceful termination if necessary. Unsupported grace
does not invent a shutdown request: the child still gets its bounded completion
wait. After force, completion is bounded by the greater of `1000` milliseconds
and the child's configured grace period.

Unavailable force, a non-completing kill, or another shutdown error raises
`&supervisor-shutdown-error`. `supervisor-shutdown-error-failures` returns an
association list of child IDs and original failures. Remaining executions stay
available for external recovery; finish them and retry shutdown to join the
helper threads. No restart work is accepted during this incomplete shutdown.

Both successful operations return the supervisor. `supervisor-running?` means
the controller is admitting normal work, including after intensity exhaustion;
it does not imply every child is alive. It is false during shutdown.

###### [!Function] `supervisor-children` _supervisor_
###### [!Function] `supervisor-child-status` _supervisor_ _child-id_
###### [!Function] `supervisor-child-ref` _supervisor_ _child-id_

Inspection returns detached association-list snapshots in specification order.
Child states are `stopped`, `starting`, `running`, `restarting`, `stopping`, or
`failed`. `supervisor-child-ref` returns the currently owned lifecycle, including
an unfinished shutdown, or `#f` after retirement or a rejected factory.
Unknown IDs raise `&assertion`.

Snapshots contain `id`, `state`, `lifecycle`, `generation`, `restart-policy`,
`shutdown`, `metadata`, `outcome`, `exit-reason`, `exception`, `result`, `forced?`,
`shutdown-failed?`, `shutdown-error`, `restart-enabled?`, and `restart-error`.
Generation increments for every accepted new lifecycle, even if its startup
fails. Invalid factory results and reused executions do not increment it.

Outcome and diagnostic fields describe the latest processed completion or
failure and remain available across successful restarts. Supervised retirement
uses logical `exit-reason` `shutdown`, while `outcome` preserves the actual
immutable reason (`normal`, `exception`, or `killed`, for example). Snapshot
containers are copies; lifecycle references and application values are not
deep-copied. Inspection describes the controller's last processed state, not a
liveness guarantee.

###### [!Function] `supervisor-stop-child!` _supervisor_ _child-id_
###### [!Function] `supervisor-restart-child!` _supervisor_ _child-id_

Manual control requires a running supervisor and returns a child snapshot.
Stop uses the child's policy and disables automatic recovery for that child.
Restart retires only that child, creates a fresh lifecycle, and reenables its
policy. Manual control is independent of the automatic grouping strategy.
A budget rejection raises `&assertion` without retiring the live child.
An admitted restart racing with shutdown may leave the child stopped.

Child factories and adapter actions run on the controller. They may inspect
supervision but cannot synchronously invoke its control operations. Invoke
shutdown and child control externally, not from an execution being awaited.

#### [§4] Supervision events

Events are detached association lists with `type`, `supervisor-id`, `child-id`,
`generation`, `timestamp`, `exit-reason`, `exception`, `outcome`, `result`,
`forced?`, and `metadata`. Supervisor-only events have `child-id` and
`generation` `#f`. Timestamps are exact monotonic microseconds.

Types include `supervisor-starting`, `supervisor-started`,
`supervisor-shutting-down`, `supervisor-shutdown`, `supervisor-failed`,
`supervisor-restart-failed`, `child-starting`, `child-started`, `child-exited`,
`child-failed`, `child-restarting`, `child-restart-failed`,
`restart-limit-exceeded`, `child-stopping`, `child-stopped`, and
`child-shutdown-failed`. Generation and private attempt tokens reject stale
completion reports.

Callbacks run in order on an independent dispatcher. Exceptions are passed
to the supervisor's captured error reporter and slow callbacks cannot stall the
controller. Complete
shutdown gives the dispatcher 100 milliseconds to drain events, then cancels
it and pending callbacks. A dispatcher that itself invokes shutdown exits
after that callback returns. Callbacks must be safe to cancel; delivery is
best-effort.

### [§3] Actor lifecycle and supervision integration

The existing `(util concurrent actor)` library provides the actor adapter and
actor-prefixed supervision facade. The native runtime and messaging operations
remain unchanged; there is no separate actor restart engine or nested actor
lifecycle/supervisor library.

###### [!Function] `make-actor-lifecycle` _actor_

Returns an opaque lifecycle adapter for an existing actor. A deferred actor
starts through `lifecycle-start!`; an already-started or completed actor is
adopted and observed. Native exceptions and normal/killed outcomes are preserved.
An actor terminated before startup is also observed as `killed`, including when
its lifecycle adapter is constructed after termination.
The actor runtime does not expose its task result, so outcome result is `#f`.

Actors have no protocol-independent graceful termination capability:
`lifecycle-terminate!` raises `&lifecycle-unsupported-operation` while active.
Finish through the application's own protocol when graceful completion is
needed. `lifecycle-kill!` delegates to native forced termination, which does not
guarantee application resource cleanup. No control message is injected into
application channels.

###### [!Function] `make-actor-child-spec` _id_ _actor-factory_ _:key_ _restart-policy_ _shutdown_ _metadata_
###### [!Function] `make-actor-supervisor` _children_ _:key_ _strategy_ _max-restarts_ _restart-window_ _event-handler_ _error-reporter_

`make-actor-child-spec` returns a generic child specification that adapts every
fresh actor returned by its zero-argument factory. It can also be passed to
the generic supervisor. Rewrapping a previously used actor does not make it a
fresh execution.

The actor supervisor delegates all lifecycle and restart decisions to the
generic supervisor. Its options, policies, strategies, errors, and event
semantics are the same.

###### [!Function] `actor-supervisor-start!` _supervisor_
###### [!Function] `actor-supervisor-shutdown!` _supervisor_
###### [!Function] `actor-supervisor-running?` _supervisor_
###### [!Function] `actor-supervisor-children` _supervisor_
###### [!Function] `actor-supervisor-child-ref` _supervisor_ _child-id_
###### [!Function] `actor-supervisor-child-status` _supervisor_ _child-id_
###### [!Function] `actor-supervisor-restart-child!` _supervisor_ _child-id_
###### [!Function] `actor-supervisor-stop-child!` _supervisor_ _child-id_

Actor inspection replaces the snapshot's `lifecycle` key with `actor`, and
`actor-supervisor-child-ref` returns the native actor. Other snapshot fields
and control-operation return conventions match the generic API.

#### [§4] Examples and message delivery

* @[-[Actor recovery and restart-limit exhaustion](../../example/concurrent/actor-supervision.scm)]
* @[-[Direct actor lifecycle management](../../example/concurrent/actor-lifecycle.scm)]
* @[-[Supervising different component models](../../example/concurrent/mixed-supervision.scm)]

Replacement actors have fresh channels unless the application deliberately
shares channels. Old references are not redirected and queued messages are not
automatically replayed. Lifecycle completion notification is local to one
execution; neither lifecycle nor supervision guarantees **exactly-once message
processing**, persistence, acknowledgements, or deduplication. Applications
remain responsible for durability and idempotency.

### [§3] Completable futures

###### [!Library] `(util concurrent completable-future)` 

A sub library of `(util concurrent)`. This library provides
Java's CompletableFuture like interface

###### [!Function] `thunk->future`  _thunk_
###### [!Function] `thunk->future`  _thunk_ _executor_

Provide a future whose value supplier is the _thunk_.

If the second form is used, then the execution will be done by the
given _executor_ otherwise `*completable-future:default-executor*`will be used.


###### [!Function] `future-map`  _proc_ _future_ _..._

_proc_ must accept the same number of arguments as the given *future*s

Apply the procedure _proc_ to the result of the *future*s.
And return a newly created future.

These procedures return immediately and the computation of
_proc_ will be done in some future.


###### [!Function] `future-map/executor` _executor_ _proc_ _future_ _..._

The same as `future-map`, the only diffrence is that it takes
_exeuctor_ as its execution environment.

###### [!Function] `future-flatmap`  _proc_ _future_ _..._

_proc_ must accept the same number of arguments as the given *future*s,
and return a future.

Apply the procedure _proc_ to the result of the *future*s.
And return a newly created future which returns the result of
the future returned by the _proc_.

These procedures return immediately and the computation of
_proc_ will be done in some future.


###### [!Function] `future-flatmap/executor` _executor_  _proc_ _future_ _..._

The same as `future-flatmap`, the only diffrence is that it takes
_exeuctor_ as its execution environment.

###### [!Function] `future-guard`  _proc_ _future_

Guards the _future_ and apply the raised condition to _proc_.

```scheme
(future-get (future-guard (lambda (e) 'ok)
                          (thunk->future (lambda () (raise 'boo)))))
```
=> ``'ok``

These procedures return immediately and the computation of
_proc_ will be done in some future.


### [§3] Atomic

###### [!Library] `(util concurrent atomic)` **[@since] `0.9.13`**

A sub library of `(util concurrent)`. This library provides atomic
operations implemented atop `(sagittarius atomic)`


The below procedures and constants are re-exported from  `(sagittarius atomic)`.

###### [!Function] `atomic?`
###### [!Function] `make-atomic`
###### [!Function] `atomic-flag?`
###### [!Function] `make-atomic-flag`
###### [!Function] `atomic-fixnum?`
###### [!Function] `make-atomic-fixnum`
###### [!Function] `atomic-pair?`
###### [!Function] `make-atomic-pair`
###### [!Function] `memory-order?`
###### [!Constant] `*memory-order:relaxed*`
###### [!Constant] `*memory-order:consume*`
###### [!Constant] `*memory-order:acquire*`
###### [!Constant] `*memory-order:release*`
###### [!Constant] `*memory-order:acq-rel*`
###### [!Constant] `*memory-order:seq-cst*`
###### [!Function] `atomic-load`
###### [!Function] `atomic-store!`
###### [!Function] `atomic-fixnum-load`
###### [!Function] `atomic-fixnum-store!`
###### [!Function] `atomic-fixnum-add!`
###### [!Function] `atomic-fixnum-sub!`
###### [!Function] `atomic-fixnum-ior!`
###### [!Function] `atomic-fixnum-xor!`
###### [!Function] `atomic-fixnum-and!`
###### [!Function] `atomic-exchange!`
###### [!Function] `atomic-fixnum-exchange!`
###### [!Function] `atomic-compare-and-swap!`
###### [!Function] `atomic-fetch-compare-and-swap!`
###### [!Function] `atomic-fixnum-inc!`
###### [!Function] `atomic-fixnum-dec!`
###### [!Function] `atomic-thread-fence`

#### Lock free queue  **[@experimental]**

Lock free queue is a queue whose operation is atomic without locking.
The implementation uses DCAS, a.k.a. `atomic-pair`.

The procedures are experimental, means it's subjected to change.

###### [!Function] `lock-free-queue?` _obj_

Returns `#t` if the given _obj_ is lock free queue, otherwise `#f`.

###### [!Function] `make-lock-free-queue` :optional (_lis_ `'()`)

Creates a lock free queue whose initial elements are the given `_lis_`

###### [!Function] `list->lock-free-queue` _lis_

Creates a lock free queue whose initial elements are the given `_lis_`

###### [!Function] `lock-free-queue` *element*s _..._

Creates a lock free queue whose initial elements are the given `_element_`s

###### [!Function] `lock-free-queue-size` (_lfq_ `lock-free-queue?`)

Returns the current size of the given lock free queue _lfq_.

###### [!Function] `lock-free-queue-empty?` (_lfq_ `lock-free-queue?`)

Returns `#t` if the given lock free queue is empty, otherwise `#f`.
	
###### [!Function] `lock-free-queue-push!` (_lfq_ `lock-free-queue?`) _e_

Pushes the given _e_ into the given lock free queue _lfq_.

###### [!Function] `lock-free-queue-pop!` (_lfq_ `lock-free-queue?`) :optional (fallback `#f`)

Retrieves an element from the back of the given lock free queue _lfq_.

It returns the _fallback_ if the queue is empty.

###### [!Function] `lock-free-queue-get!` (_lfq_ `lock-free-queue?`) :optional (fallback `#f`)

Retrieves an element from the front of given lock free queue _lfq_.

It returns the _fallback_ if the queue is empty.

###### [!Function] `lock-free-queue->list` (_lfq_ `lock-free-queue?`)

Returns all elements of the given _lfq_ as a list.

###### [!Function] `lock-free-queue-remove!` (_lfq_ `lock-free-queue?`) _e_ :optional (_=_ `equal?`)

Removes the given element _e_ from the _lfq_ and returns the removed
elements.

Optional argument _=_ specifies how to compare.

###### [!Function] `lock-free-queue-remp!` (_lfq_ `lock-free-queue?`) _pred_

Removes all the element satisfying the given _pred_ and returns the removed
elements.
