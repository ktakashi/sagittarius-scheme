[§1] Continuation capture and invocation
=======================================

[VM architecture](../vm.md) |
[Stack and frames](stack.md) |
[C interaction](c-interface.md) |
[Execution](execution.md) |
[Instructions](instructions.md)

[§2] What is captured
----------------------

A continuation procedure is a C-backed procedure created by
[`make_cont_subr`](../../../src/vm.c#L2582). Its private data contains an
`SgContinuation *` and, for prompt-delimited operations, a capture-time
`SgPrompt *`. Calling it enters `throw_continuation` through ordinary
procedure dispatch.

For a full capture,
[`Sg_VMCallCC`](../../../src/vm.c#L2679) preserves:

| State | Representation |
| ----- | -------------- |
| Pending return actions and saved slots | `cont->cont`, referring to the heap-preserved `SgContFrame` chain. |
| Dynamic-wind context | `cont->winders`. |
| Native boundary identity | `cont->cstack`, referring to the current live C boundary at capture time. |
| Continuation marks | A frozen, shared mark-chain root in `cont->marks`, with persistent key/value entries. |
| Continuation kind | `SG_FULL_CONTINUATION`. |

This is not a byte-for-byte snapshot of `SgVM`. In particular, capture does
not save the current `ac` as the eventual result, nor does it copy the
current C activation. The saved frames describe what should happen when
the capture operation returns. Invocation supplies that return's values.

`SgContinuation` also has error-handler/escape-point fields; their use by
[`Sg_VMWithErrorHandler`](../../../src/vm.c#L1628) should not be confused
with the fields initialized by a normal full capture.

[§2] Preserving frames in the heap
----------------------------------

[`save_cont`](../../../src/vm.c#L1697) is shared by continuation capture,
stack spilling, and stack-trace attachment. It preserves the
stack-resident prefix of the current continuation chain; an older heap
tail is already preserved and is shared.

```mermaid
flowchart LR
    subgraph Before["Before preservation"]
        VM0["vm.cont"] --> S2["Stack frame: newest saved caller"]
        S2 --> S1["Stack frame: older saved caller"]
        S1 --> H0["Already saved heap tail"]
    end
    subgraph After["After preservation"]
        VM1["vm.cont"] --> H2["Heap copy and saved slots"]
        H2 --> H1["Heap copy and saved slots"]
        H1 --> H0
    end
    S2 -. "forwarding record" .-> H2
    S1 -. "forwarding record" .-> H1
```

The two passes are:

1. Copy each stack-resident record with
   [`save_a_cont`](../../../src/vm.c#L1660). For a Scheme record, copy
   its `size` preceding slots into its heap `env`. For a C continuation,
   copy its record and trailing opaque payload together. Replace the old
   record's `prev` with a forwarding pointer and set `size = -1`.
2. Follow those forwarding pointers to repair references held by the VM,
   live `SgCStack` records, prompt nodes, continuation marks, active error
   escape points, and floating escape points.

The second pass is essential: a native boundary's `cont`, for example,
must still identify its boundary frame after that frame leaves the stack.
The native boundary itself has not moved into the heap.

Full capture then allocates the continuation object, records the dynamic
state, shares the preserved marks through
[`share_cont_marks`](../../../src/vm.c#L1755), wraps the object as a
procedure, and schedules the receiver with `Sg_VMApply1`.

Capture cost includes newly preserved frames/slots and freezing the newly
shared mark prefix. Previously frozen mark suffixes and heap frame tails are
reused. Capturing an unchanged, already-preserved mark root takes constant
mark-snapshot work; this does not make the entire `call/cc` constant-time.
Native stack memory is not copied.

### [§3] Shared mark state

Shared `SgMarkEntry` lists are immutable. Replacing a shared key copies only
the entry prefix through that key, preserving its position and sharing the
unchanged suffix. Exclusively owned entries retain in-place value replacement;
new keys are prepended. Scheme keys/values, mutable boxes,
and parameter cells retain their original identities; binding replacement
is isolated, but mutation of a referenced Scheme object is not rolled back.

`SgContMarks` has a writable live prefix and a frozen suffix, identified by
`sharedP`. Before changing a frozen current wrapper, the VM detaches that
wrapper only. Popping or installing a context changes the VM root, never a
captured link. This also protects a saved continuation after it has been
resumed and its live branch changes marks.

`entriesSharedP` separately protects borrowed entry lists: bounded capture can
share a payload without freezing the original wrapper. A writable wrapper
therefore does not imply writable entries. Both flags are initialized by
`make_cont_marks`; publishing a frozen wrapper also protects its entries.

[`snapshot_cont_marks`](../../../src/vm.c#L1773) preserves frames before
freezing roots retained by winders, handler callbacks, or initial-context
save/restore. Promotion repairs only the unshared prefix. Prompt transfers
can leave logical mark records for discarded physical frames; before
freezing, any remaining stack reference is made virtual (`frame == NULL`).
The record and its entries remain, including observable empty-frame grouping.
Frozen frame references therefore never point into the reusable VM stack.

Delimited capture still copies its bounded wrapper segment, in the existing
reverse order; splicing copies/reverses wrappers onto the invocation chain.
Both reuse immutable entries. Neither operation mutates a captured tail or
retains an unbounded outer mark chain in place of its delimited segment.

[§2] Invoking a full continuation
---------------------------------

[`throw_continuation`](../../../src/vm.c#L2529) first checks continuation
barriers, then decides whether a live C boundary must be crossed.

```mermaid
flowchart TD
    Invoke["Call captured continuation with zero or more values"]
    Barrier{"Would this enter a barrier from outside?"}
    Error["Raise continuation violation"]
    Same{"Saved C boundary is current?"}
    Ancestor{"Saved boundary is in the live C boundary chain?"}
    Jump["Set ESCAPE_CONT; longjmp to current recovery point"]
    Unwind["evaluate_safe forwards outward until target boundary"]
    Preserve["Preserve current VM frames; do not jump to expired C state"]
    Wind["Compute and run dynamic-wind transitions"]
    Install["Install saved frames, marks, and winders; rebuild prompts"]
    Results["Set supplied result values; set pc to RET"]
    Resume["RET restores the next saved VM return action"]
    Invoke --> Barrier
    Barrier -- Yes --> Error
    Barrier -- No --> Same
    Same -- Yes --> Wind
    Same -- No --> Ancestor
    Ancestor -- Yes --> Jump --> Unwind --> Wind
    Ancestor -- No --> Preserve --> Wind
    Wind --> Install --> Results --> Resume
```

The full-continuation completion in
[`cont_invoke_complete`](../../../src/vm.c#L2153) replaces `vm->cont`,
`vm->marks`, and `vm->dynamicWinders`, then rebuilds prompt bookkeeping from
the installed frame chain.

[`throw_continuation_end`](../../../src/vm.c#L2343) delivers invocation
arguments as the capture's results:

- Zero values: `valuesCount = 0`, `ac = SG_UNDEF`.
- One value: `valuesCount = 1`, value in `ac`.
- More values: first in `ac`, the rest in the VM values buffers.

It sets `pc` to the small `return_code` sequence containing `RET`.
Resumption therefore uses the normal frame restoration rules; it is not
a jump directly to a saved `ac`/`pc` register snapshot.

### [§3] Native boundaries are not resurrected

If a full continuation's recorded C boundary is an active ancestor,
`evaluate_safe` unwinds intervening entries with `longjmp` until that
boundary handles the transition. If the boundary is absent, invocation
can install the saved Scheme frames but does **not** jump to the old
`jmp_buf`.

This distinction does not guarantee that returning through an arbitrary
expired boundary will succeed. `run_loop` stops at a boundary record;
`evaluate_safe` then checks its relationship to the current entry.
Unmatched boundaries outside the explicitly handled completion/sentinel
cases raise `"attempt to return from C continuation boundary."`

See [C boundaries and non-local exits](c-interface.md) and
[`evaluate_safe`](../../../src/vm.c#L4019). A saved Scheme continuation
is not a mechanism for restoring the local variables or instruction
position of a C function that has returned.

### [§3] Repeated invocation

Popping a heap Scheme frame copies its saved slots to the working stack;
it does not destructively pop the captured heap chain. A continuation
procedure is not consumed by a call. Repeated invocation can replay the
saved Scheme return actions and any captured C-continuation callbacks.

This does not reverse heap mutation or external effects. It also does
not remove the prompt/barrier and C-boundary checks on each invocation.

[§2] Dynamic state participates in control transfer
---------------------------------------------------

### [§3] Dynamic winders

[`Sg_VMDynamicWind`](../../../src/vm.c#L1529) implements before/body/after
sequencing through C-continuation callbacks. A winder holds its `before`
and `after` procedures and the marks associated with its installation.
The normal body-return path also preserves multiple result values while
the `after` thunk runs.

For a continuation transfer,
[`throw_cont_compute_handlers`](../../../src/vm.c#L2477) compares the
current and target winder contexts. For a full transfer it arranges
leaving thunks from inner to outer and entering thunks from outer to
inner, excluding shared winders.

For a full transfer (`prompt == NULL`), identical current and captured
winder-list objects need no transition. The helper returns `SG_NIL` before
`remove_common_winders`: this stage takes constant work, traverses no chain,
allocates no transition bookkeeping, and schedules no thunks. Identity includes
the empty list; distinct lists still use the existing algorithm, even when
their contents match.

This skips only handler construction. Barrier checks and native-boundary
unwinding still precede it; completion still installs captured frames and
marks, rebuilds prompts, and delivers every supplied value. Identical winders
do not imply identical marks, parameters, or result values. Prompt-specific
transfers and the separate `call_in_cont_compute_handlers` policy are unchanged.
Eligibility uses the initialized prompt argument, not the continuation kind:
temporary abort contexts initialize only selected continuation fields.

`PROF_INSN` builds report `WINDERS:` hit, nonempty-hit, fallback, and observed
process-byte counters. The byte counter surrounds only the eligible helper
branch and observes the process-wide allocator; a zero-allocation assertion
requires a single Scheme mutator and positive hit counts. It says nothing
about allocation elsewhere in invocation. Normal builds contain none of this
instrumentation.

[`cont_invoke_body` and `cont_invoke_cc`](../../../src/vm.c#L1902)
run those thunks one at a time using `Sg_VMApply0` and a saved C
continuation. They update the active winder chain and relevant marks as
the transition proceeds. The thunks are Scheme calls and may themselves
perform non-local transfers; this is not an indivisible memory restore.

### [§3] Marks, parameters, and handlers

The mark chain associates entries with continuation frames, and can also
contain virtual mark-only records. Mark entries affect observable dynamic
state: the runtime obtains the current parameterization and the current
exception-handler chain through continuation marks.

Consequently, preserving only stack slots is insufficient. Capture retains
immutable mark bindings; restoration/splicing selects the corresponding mark context.
The winder machinery normally runs a thunk with its installation-time
marks, with an explicit different policy for composable transfers.

Sources:
[`vm_add_cont_marks`](../../../src/vm.c#L2968),
[`current exception handlers`](../../../src/vm.c#L378),
[`Sg_CurrentParameterization`](../../../src/parameter.c#L67).

[§2] Prompts, composable continuations, and barriers
---------------------------------------------------

A prompt has a tag, handler, C boundary, installation-time winders, and
barrier flag. Its VM frame has `type == PROMPT_FRAME` and stores the
`SgPrompt *` in `pc`. A separate prompt-node chain locates installed
prompts.

[`Sg_VMCallCP`](../../../src/vm.c#L2929) pushes and installs such a frame
before scheduling its body. A prompt frame is not itself a new C entry.

| Capture entry | Saved C boundary | Invocation model |
| ------------- | ---------------- | ---------------- |
| `Sg_VMCallCC` | Current `vm->cstack`. | Replace the current continuation with the full saved chain. |
| `Sg_VMCallComp` | `NULL`. | Copy/splice the captured segment through its capture-time prompt onto the invocation continuation. Do not discard the invocation continuation as a full throw does. |
| `Sg_VMCallDelimitedCC` | `NULL`. | Abort to the currently matching prompt, establish the prompt context, and restore/compose the captured segment according to the prompt-handler path. |

Sources:
[`full and composable capture`](../../../src/vm.c#L2536),
[`delimited capture`](../../../src/vm.c#L2690),
[`operation completion`](../../../src/vm.c#L2004).

Although their *semantic* extent is prompt-delimited, both prompt-based
capture functions currently call `save_cont` for the whole stack-resident
frame prefix, not just the delimited segment. The composable-capture
implementation explains why partially preserving that prefix would
violate its current representation invariant.

[`splice_cont`](../../../src/vm.c#L1926) copies saved records through the
capture-time prompt and links the resulting segment to the invocation
chain. Mark splicing and winder merging are separate operations.

[`Sg_VMAbortCC`](../../../src/vm.c#L3827) discards work up to an installed
prompt and invokes its handler after the winder transition. Crossing a C
entry uses `SG_VM_ESCAPE_ABORT`, not a copy of the native stack.

Barriers are specially flagged prompt records. The VM rejects composable
capture past a barrier and rejects invocation that would enter a captured
barrier no longer present in the current context. Missing/stale prompts
raise continuation violations, rather than being treated as ordinary
return addresses.

Sources:
[`barrier checks`](../../../src/vm.c#L1720),
[`barrier installation`](../../../src/vm.c#L2807).

Behavioural examples already live in the
[`continuation tests`](../../../test/tests/sagittarius/continuations.scm)
and [`partial-continuation tests`](../../../test/includes/partcont.scm).
