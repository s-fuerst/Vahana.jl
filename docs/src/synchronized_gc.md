# Synchronized garbage collection in MPI simulations

This page describes the proposed `GCSettings` API and scheduling policy.
They are not yet implemented. The defaults are starting points for benchmarks,
not recommendations for production runs.

## Why synchronize garbage collection?

Julia normally decides when to collect garbage independently on each MPI
rank. Suppose rank 3 spends 300 ms collecting garbage while the other ranks
finish their work in 1 ms. At the next collective operation, the other ranks
may spend nearly 300 ms waiting for rank 3. If rank 7 collects garbage in the
next transition, the entire simulation may pay a similar delay again.

Vahana aims to overlap those pauses by asking all ranks to collect garbage
at the same transition boundary. This can reduce elapsed time even if some
ranks spend more time collecting garbage. It also has a cost: every decision
requires communication, and some ranks may collect very little garbage.
Measure wall time across all ranks to decide whether synchronization helps.

## Choosing a strategy

The proposed `gc_strategy` keyword of `create_simulation` selects which
collections Vahana schedules:

- `:off` (default) leaves scheduling to Julia. Vahana does not perform an
  initial collection or add a collective decision to each transition.
- `:full` schedules full collections across ranks. Julia continues to
  schedule incremental collections independently.
- `:both` also schedules incremental collections across ranks. Automatic
  incremental collections remain available as a safety net.

A single-rank run always behaves as `:off`. Use the same strategy and
settings on all participating ranks. The examples below illustrate the
planned interface and assume that `model` has already been defined.

```julia
sim = create_simulation(model; gc_strategy = :full)
```

To adjust the heuristics, pass an immutable `GCSettings` instance. Omitted
keywords retain their defaults. For example, to request full collections
earlier and adapt faster to changes in allocation patterns:

```julia
settings = GCSettings(projected_pressure = 0.7, smoothing = 0.3)
sim = create_simulation(model; gc_strategy = :full, gc_settings = settings)
```

## Establishing a memory budget

After `finish_init!`, immediately before the first collective `apply!`,
Vahana requests a full collection on all ranks. Each rank measures the
size of its live Julia heap. Once all local ranks have finished collecting,
one rank per node reads `Sys.total_memory()` and `Sys.free_memory()` and
shares the readings with the other local ranks.

Only the available memory is divided among the ranks. Each rank keeps its
own live heap as the starting point for its budget:

```text
extra capacity = floor(memory_safety_factor * available bytes / local ranks)
heap budget    = initial live heap + extra capacity
```

`memory_safety_factor` defaults to `0.75` and must be strictly between zero
and one. The remaining fraction leaves room for MPI buffers, compilation,
native libraries, other processes and unexpected memory use. Reducing the
factor leaves more memory for these uses but gives the Julia heap less room
to grow before Vahana requests a collection.

For example, suppose a node has 16 GiB available after the initial collection
and runs eight ranks. With the default factor, each rank receives 1.5 GiB of
additional capacity. A rank with a 1 GiB live heap gets a budget of 2.5 GiB;
a rank with a 2 GiB live heap gets 3.5 GiB. A known lower Julia memory
ceiling can reduce these budgets.

The calculation does not require Slurm. It assumes that all local ranks
share the memory pool reported by Julia. A limit that applies to just one
rank may be divided unnecessarily, and a scheduler limit that Julia cannot
see may cause Vahana to overestimate available memory. The initial reading
is a snapshot, not a reservation. Neither the budget nor Julia's memory
ceiling guarantees that the process will not run out of memory.

## Predicting the next transition's allocations

Each rank keeps its own history of bytes allocated, keyed by `typeof(func)`.
This includes anonymous functions. Calls with the same function type share
one history, even if they process different numbers of agents. The predictor
uses total bytes per transition, not bytes per agent. It counts allocations
that become garbage during the transition as well as those that remain live.

The first call has no forecast. Vahana can still assess current pressure and
runtime signals. The first completed call supplies the initial average and
most recent observation. Later calls update two estimates:

- The **weighted average** estimates how many bytes the transition usually
  allocates on this rank.
- The **weighted absolute deviation** estimates how far a new observation
  typically falls from the previous average, regardless of direction. If
  the previous average was 100 MiB, both 80 MiB and 120 MiB differ from it
  by 20 MiB.

`smoothing` controls the weight of the newest observation in both estimates.
It must be greater than zero and at most one. At the default of `0.2`, each
update gives the new observation 20% of the weight and retains 80% of the
previous estimate. Larger values adapt faster; smaller values reduce the
influence of individual observations.

For an observation of `x` bytes and weight `w = smoothing`, the updates are:

```text
new average   = (1 - w) * old average + w * x
new deviation = (1 - w) * old deviation + w * abs(x - old average)
```

`deviation_factor` controls how much additional memory is anticipated for
transitions with fluctuating allocation requirements. Larger values result
in more conservative predictions. The prediction is never lower than the
most recent allocation.

```text
forecast = max(last allocation, average + deviation_factor * deviation)
```

For example, suppose the last call allocated 110 MiB, the weighted average
is 100 MiB and the weighted deviation is 15 MiB:

| `deviation_factor` | Average plus margin | Forecast |
| ---: | ---: | ---: |
| 0 | 100 MiB | 110 MiB |
| 1 | 115 MiB | 115 MiB |
| 2 (default) | 130 MiB | 130 MiB |
| 3 | 145 MiB | 145 MiB |

A factor of zero removes the deviation-based margin, not the lower bound
from the most recent call. The margin is not a statistical confidence
interval. A sudden change in workload can exceed the forecast.

## Deciding when to request a full collection

Pressure measures how much of the room for heap growth has been used.
The reference point is the live heap after the **most recent** full
collection, not the initial heap and not the node's total physical memory.
After each full collection, Vahana updates that reference point without
adding another share of available node memory to the budget.

```text
capacity           = heap budget - live heap after the last full collection
growth             = current heap - live heap after the last full collection
current pressure   = growth / capacity
projected pressure = (growth + forecast) / capacity
```

These ratios apply only when capacity is positive. If the live heap already
fills the budget, repeating a full collection may not help. Vahana must
handle exhausted capacity separately rather than divide by zero.

Three thresholds, each between zero and one inclusive, control two distinct
reasons to request a full collection:

1. **Anticipated demand.** If projected pressure exceeds `projected_pressure`
   (default `0.8`), request a full collection before the next transition.
   Lowering this threshold leaves a larger margin for forecast errors.
2. **Poor reclamation.** If current pressure exceeds `current_pressure`
   (default `0.5`), consider whether incremental collections are reclaiming
   enough memory. If their efficiency stays below `min_efficiency` (default
   `0.3`) across successive observation windows, a full collection may help.
   Raising `min_efficiency` makes this condition easier to meet.

For example, a rank has a 3 GiB budget and retained 2 GiB after its last
full collection. Its current heap is 2.6 GiB, so it has used 60% of its
1 GiB growth capacity. A forecast of 0.25 GiB raises projected pressure to
85%. With the defaults, projected demand alone triggers a full request.
A forecast of 0.1 GiB would instead give 70% projected pressure. In that
case, the efficiency check still applies because current pressure exceeds
50%, but current pressure alone does not trigger a full request.

### Measuring reclamation

Over a window containing incremental collections but no full collection,
Vahana estimates how many bytes were reclaimed from the change in heap size:

```text
reclaimed bytes = allocated bytes - (final heap - initial heap)
efficiency      = reclaimed bytes / allocated bytes
```

If a rank allocates 100 MiB and its heap grows by 80 MiB, the estimated
efficiency is 20%. If the heap shrinks by 20 MiB instead, efficiency is
120%: the collector also reclaimed memory allocated before the window.
Windows without a collection or without positive allocations do not provide
an efficiency measurement.

Runtime signals can also influence the decision. To avoid repeatedly
collecting a large live model, the policy considers how much the previous
full collection reclaimed and whether the heap has grown since then.

## Reaching a collective decision

Before transition preparation and neighborhood searches, each rank requests
no collection, an incremental collection or a full collection. An MPI maximum
reduction selects the strongest request. A full request on any rank takes
priority over all incremental requests.

With `:both`, the incremental decision compares allocations since the last
collection plus the forecast with a separate allocation budget. The formula
for this budget is still under evaluation. An incremental request describes
what Vahana asks Julia to do, not a guarantee of the sweep Julia performs.

Where Julia supports it, Vahana disables automatic full collections during
active scheduling and enables them again in `finish_simulation!`. These
controls affect the entire Julia process. The design assumes one active
simulation per process. The memory ceiling set on first activation persists
after the simulation ends.

## Comparing configurations

Start with matched `:off`, `:full` and `:both` runs. Keep the model, inputs,
partitioning and rank count fixed. Use fresh MPI processes for each run so
that a previous memory ceiling cannot affect the comparison. Measure startup
and steady-state wall time separately, and check peak memory use.

Change one setting at a time. If allocation demand grows rapidly, try a
larger `smoothing` value. If it fluctuates around a stable average, try a
larger `deviation_factor`. If full collections occur too often and reclaim
little memory, compare less aggressive pressure and efficiency thresholds.
Verify that any improvement persists with instrumentation disabled.
