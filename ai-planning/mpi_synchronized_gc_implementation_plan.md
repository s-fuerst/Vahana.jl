# MPI-Synchronized Garbage Collection: Implementation Plan

The objective is to reduce simulation wall time lost when different MPI
ranks pause for garbage collection (GC) at different points in the same
sequence of transitions. Minimize the time to finish the workload, not the
number of collections or the sum of GC times over ranks.

This is a design and implementation plan, not a description of an existing
API. The two experimental policies and the reference run are agreed. The
thresholds, the minor collection budget and the eventual default are not.

## Scope

Add a simulation option `gc_strategy` to `create_simulation`. Compare three
configurations with the same model, partition, inputs and instrumentation:

| Strategy | Scheduled by Vahana | Automatic minor GC | Automatic full GC |
| --- | --- | --- | --- |
| `:off` | Nothing | Unchanged | Unchanged |
| `:full` | Full collections | Enabled | Suppress if supported |
| `:both` | Minor and full collections | Enabled | Suppress if supported |

- Default to `:off` during evaluation. With one rank always use `:off`,
  regardless of the requested strategy. Do not change Julia settings, train
  predictors or add GC collectives in the disabled path. Use existing
  instrumentation unchanged for the baseline.
- Both active policies are preventive. Do not disable the entire Julia GC
  and do not deliberately induce automatic GC pauses to learn thresholds.
  Automatic minor collections can still occur during a transition.
- Use the same full collection policy in both experiments. The only intended
  difference is whether Vahana also requests minor collections.
- Derive memory budgets from available node memory. Do not require a fixed
  user-supplied memory limit, a collection period or per-model statistics.
- Limit the first implementation to collective `apply!` boundaries. Do not
  add MPI calls in agent loops, Julia GC callbacks or finalizers.

### Motivation and evidence

In the 128-rank trace ending in `9764503.h5` (four nodes, 32 ranks per
node, equal partition), the `apply_total` records show:

| Transition | Caller | Ranks reporting GC time | Median duration |
| --- | --- | --- | ---: |
| 47 | `sample_remove` | None | 0.50 ms |
| 48 | `remove_agent` | None | 1.03 ms |
| 53 | `sample_remove` | 100, 104 | 342.57 ms |
| 54 | `remove_agent` | 89 | 343.19 ms |

The important observation is that two consecutive transitions were slow on
all ranks while different ranks reported pauses. The trace does not tell us
whether these were full or minor collections. Do not classify pauses by
length or attribute every millisecond of MPI waiting to GC.

## 1. Add configuration, state and Julia runtime adapters

Add `src/GarbageCollection.jl` and include it from `src/Vahana.jl` before
the generated simulation type in `src/Simulation.jl`. Keep policy decisions
independent of instrumentation and isolate internal Julia interfaces here.

- `GCSettings`: public, immutable tuning parameters with keyword defaults.
- `GCRuntime`: effective policy, rank-local budgets, snapshots, prediction
  table, last full collection baseline, recovery state and activation status.
- `GCTransitionStats`: sample count, last allocation, exponentially weighted
  mean and weighted absolute deviation.
- `GCJuliaState`: process-wide capabilities and a memory setup flag.
  Never serialize process pointers.

### 1.1 Public configuration

Export `GCSettings` from `src/Vahana.jl`. Keep `gc_strategy` separate so
that selecting `:full` or `:both` requires no knowledge of the heuristics.
Add an optional `gc_settings` keyword to `create_simulation`, defaulting to
`GCSettings()`. Forward both keywords through the convenience constructors.
For example, a benchmark can pass `gc_settings = GCSettings(smoothing = 0.1)`
to vary only the predictor's response to new observations.

| Keyword | Trial default | Meaning |
| --- | ---: | --- |
| `projected_pressure` | 0.8 | Full GC threshold including forecast demand |
| `current_pressure` | 0.5 | Pressure threshold for the efficiency check |
| `min_efficiency` | 0.3 | Minimum fraction of allocated bytes reclaimed |
| `memory_safety_factor` | 0.75 | Usable fraction of available node memory |
| `smoothing` | 0.2 | Weight of a new allocation observation |
| `deviation_factor` | 2.0 | Multiplier of weighted absolute deviation |

Define defaults only in the `GCSettings` constructor. Validate all values at
construction: reject non-finite inputs, require pressure and efficiency
fractions in [0, 1], a safety factor in (0, 1), smoothing in (0, 1] and a
non-negative deviation multiplier. Validate `gc_strategy` separately in
`create_simulation`. Use the same settings on all MPI ranks. Store concrete
values per simulation; avoid globals, environment overrides and checks for
omitted keywords in the transition loop. Keep the disabled path cheap.

Preserve settings when copying a simulation. Learned statistics may be
copied by value, but reset runtime measurements and initialization flags.
Apply the same rule to restarts. Add minor budget and hysteresis parameters
only once their formulas and valid ranges are defined.

### 1.2 Capability detection and fallback

Use `Libdl` as a standard library dependency. Resolve optional symbols at
runtime, not during precompilation or by comparing Julia version numbers.
Check the semantics and signatures for each supported Julia release and GC
implementation. A symbol alone does not establish semantic compatibility.

| Interface | Use |
| --- | --- |
| `jl_gc_get_max_memory` | Optionally check the current ceiling |
| `jl_gc_set_max_memory` | Set the process ceiling once, without restoration |
| `jl_gc_enable_auto_full_collection` | Disable in 2.2, enable at shutdown |
| `Base.full_sweep_reasons()` | Optional diagnostic and policy input |

Neither setter requires a getter. Do not save previous settings. Resolve
capabilities on all ranks and agree on common behavior before mutation. If
a setter is missing on any rank, skip that optimization everywhere, warn
once on rank zero and continue. Missing reason counters must not disable
scheduling. Keep fallback state internal and check warnings when comparing runs.


## 2. Derive the budget and manage process-wide settings

### 2.1 Determine the available memory

Use the same procedure on a desktop running OpenMPI and on a cluster.
Use Julia's memory queries only. Do not parse cgroup files, inspect Slurm
variables or require a scheduler. Julia and libuv account for resource
limits they recognize; a scheduler allocation is not necessarily visible.

1. After the initial full GC, each rank measures its own heap baseline H
   with `Base.gc_live_bytes()`. Synchronize local ranks before sampling
   memory so that no rank is still performing its initial collection.
2. Once per node, local rank zero reads `Sys.total_memory()` and
   `Sys.free_memory()`. Broadcast both values (or an unavailable status)
   over the shared-memory communicator. Use total memory as a sanity bound,
   not as the amount available for new allocations.
3. Divide only the available bytes F among the N local ranks (`mpi.shmsize`).
   For each rank, compute its candidate heap budget in bytes as
   `H + floor(s * F / N)`, where s is `memory_safety_factor`.
   Tune it in benchmarks to leave room for growth in MPI buffers, JIT
   code, other applications and non-heap allocations. Do not apply it to H.
4. Respect known lower limits. If available, use `jl_gc_get_max_memory`
   to cap the result by the current Julia ceiling. A missing getter does not
   prevent use of the setter. On later activations also respect the ceiling
   already set by Vahana. Check arithmetic for overflow and require positive
   headroom above H.

For example, with 16 GiB available, eight local ranks and an illustrative
factor of 0.75, each rank receives 1.5 GiB of additional headroom. Ranks
with 1 and 2 GiB of heap therefore get candidate budgets of 2.5 and 3.5 GiB.
Already occupied shared memory is not deducted again. Never sum rank RSS.

The first implementation assumes that local ranks share the memory pool
seen by local rank zero. A rank-specific limit can lead to double division;
an invisible parent limit can overstate available memory. The snapshot is
an estimate, not a reservation or Julia's next GC threshold. Do not poll
memory on every transition. If readings are missing, zero, inconsistent
or leave no usable headroom, agree on a fallback across all ranks before
changing process settings. Do not suppress automatic full GC on that basis.

### 2.2 Activation and cleanup

Activate lazily after `finish_init!`, immediately before the first collective
`apply!`. Perform an initial collective full GC per active simulation, then
establish its baseline and budget as described above. Only after validation
set the effective memory ceiling once per MPI process on first active use.
Leave it in place after `finish_simulation!`, including between successive
simulations. Track startup cost separately.

Assume only one simulation is active at a time per MPI process. Sequential
runs are supported. Apply both calls below only for multiple MPI ranks,
an active GC strategy and an available `jl_gc_enable_auto_full_collection`:

- During activation, after budget validation, call
  `jl_gc_enable_auto_full_collection(0)`.
- In `finish_simulation!`, call `jl_gc_enable_auto_full_collection(1)`.

Do not query, save or track the automatic full collection state. Repeating
an enable call is harmless. Never call MPI from finalizers or rank-local
exception handlers.

**Exit criterion:** automatic full collections are enabled at shutdown for
supported active runs. The memory ceiling persists across runs.

## 3. Measure GC activity internally and learn allocation demand

### 3.1 Rank-local runtime measurements

Only active policies take controller snapshots. They must work unchanged
when instrumentation is disabled. Keep counters, heap estimates, budgets,
forecasts, effectiveness, request levels and reasons in Vahana's runtime
state. Retain only the history needed by the policy, not a transition log.
Do not export these values as instrumentation fields or HDF5 metadata.

Use `Base.gc_num()` and `Base.GC_Diff` for allocations, pause counts and
full sweeps. Keep the counts separate: one pause can include multiple
sweeps. Measure scheduled collections separately from transition work.
Other Julia tasks may contribute to process-wide deltas. An unscheduled
collection may also be an explicit call by model code.

For allocated bytes A and `Base.gc_live_bytes()` estimates H0 and H1,
estimate reclaimed bytes as `F = A - (H1 - H0)`. Julia resets its internal
`freed` counter after a collection. The balance spans multiple collections
but neither measures RSS nor identifies unreachable old objects. Check
snapshot consistency under multiple threads and handle unavailable readings
as unknown, not zero.

### 3.2 Transition predictor

Measure work after the policy check and any scheduled collection. Include
read/write preparation, neighborhood construction, the transition loop,
communication and write finalization. Exclude the controller's own cost.

Maintain a rank-local table keyed solely by `typeof(func)`. Repeated calls
through the same anonymous function type share history. Do not store closure
objects, use display names, extend the key with read/write sets or normalize
by the number of agents. Never reduce Julia type identities across ranks.

Predict before updating. For the first observation report an unknown
forecast, not a measured zero. Seed the mean and last value from the
first completed call. Use `smoothing` as the weight of the new observation
in both the mean and absolute deviation. Compute the deviation against the
previous mean. Predict `max(last, mean + deviation_factor * deviation)`.

Evaluate underprediction frequency and magnitude for random and geometric
searches, changing density, agent removal and uneven partitions. Separate
first-use compilation from steady-state behavior in the analysis. A forecast
is not an upper bound; an unexpectedly large single transition remains a
memory risk even when the previous forecast was accurate.

## 4. Implement collective full collection scheduling

### 4.1 Local decision

Use the latest post-full heap estimate Hf, current estimate H, working budget
M and next predicted allocation A. If M is greater than Hf, estimate the
fraction of remaining headroom consumed after the next transition as
`(H - Hf + A) / (M - Hf)`. Handle exhausted headroom separately. For an
unknown forecast still evaluate current pressure and runtime signals.

Initial hypotheses for policy tests, not agreed production constants:

- Request a full collection when projected pressure exceeds
  `projected_pressure` or Julia reports a new maximum-memory signal. This
  relative threshold is distinct from Julia's own soft ceiling calculation.
- When `(H - Hf) / (M - Hf)` exceeds `current_pressure`, consider a full
  collection if the reclaimed fraction in successive minor-only observation
  windows falls below `min_efficiency`.
  Use sums over windows with actual collections and positive allocation.
  No collection is not evidence of an ineffective collection. Reclamation
  can exceed allocations when older garbage is released.
- Consider a new heap-growth signal together with measured pressure. Never
  trigger solely on the promotion counter. Reset the measurement window
  after full sweeps and do not mix scheduled full GC into minor efficiency.

On Julia 1.12 the stock collector continues counting full sweep reasons
while automatic full sweeps are suppressed. These are decisions about a
future sweep, not counts of completed collections. A local experiment with
stable retained data produced a promotion signal at every minor collection.
Read deltas, exclude forced collections and tolerate missing or renamed
reasons. Measure the allocation cost of `Base.full_sweep_reasons()` before
putting it on the hot path. Prefer omitting this optional input to relying
on an unverified raw counter layout.

### 4.2 Collective boundary

Place the policy check before `prepare_read!`, write preparation and
neighborhood work in the common `apply!` path. Every active rank contributes
exactly one integer to a world `MPI.MAX` reduction, including ranks with no
local agents. Values are 0 for no request, 1 for minor and 2 for full. Full
wins. All ranks act on the same result. Initially retain the existing two
barriers around the transition loop; neither precedes all preparation.

The reduction coordinates the decision, not identical start or finish times.
Do not add a trailing barrier without demonstrating a need. Distinguish
local requests from participation in a collection another rank requested.

### 4.3 Optional timing events

Add three event labels to the existing instrumentation as the respective
operations are implemented. Follow the conventions in `src/Instrumentation.jl`.
No separate instrumentation phase, new fields, HDF5 table or dashboard
changes are required. Reuse event duration, `gc_pause_ns` and
`allocated_bytes` where available.

| Event | Interval |
| --- | --- |
| `gc_allreduce` | Collective decision including waiting |
| `gc_minor` | Explicit incremental collection request in `:both` |
| `gc_full` | Initial and subsequent full collections in either active mode |

Record the initial `gc_full` outside `apply_total` to separate startup cost.
Nest subsequent policy events under the corresponding `apply_total`.
Do not time local policy evaluation separately in the trace. If needed,
measure it with BenchmarkTools outside the simulation loop.
Keep the transition number fixed until `apply_total` closes. Labels describe
requests, not observed sweep types. Emit no policy events in `:off`.
Instrumentation must never control whether an MPI operation runs.

### 4.4 Recovery and hysteresis

After a full collection measure reclamation and refresh the baseline on
all ranks. Do not repeatedly collect a large live model without evidence of
new allocation or growth. If little is reclaimed and headroom is exhausted,
warn once and re-enable automatic full collections under the conditions
in Section 2.2. Coordinate mode changes collectively; never skip a reduction
on just one rank.
This fallback cannot guarantee survival of a transition exceeding the job
limit. Validate with bounded stress tests, not by exhausting a shared node.

## 5. Extend the policy to `:both`

Keep the full request unchanged and give it priority. In the absence of a
full request, compare allocations since the last observed collection plus
forecast demand with a separate minor allocation budget. Refresh accounting
after scheduled and unscheduled collections. If a transition contains
multiple collections, use verified post-collection counters where available;
do not count all bytes in that transition as allocated after its last GC.

The minor budget is the main open design question. Test several fractions
of available heap headroom with synthetic inputs and live MPI runs. Compare
forecast misses and request frequency in internal tests. Do not treat
`Base.gc_num().collect` as the adaptive heap target. Do not schedule
calibration misses. A forecast larger than the
entire budget must not cause repeated ineffective pre-collections on an
already clean heap. Record this case separately.

Request an incremental collection via `GC.gc(false)` and a full collection
via `GC.gc(true)`. Verify actual sweep counters rather than assuming a request
determines the observed work on every Julia version. Manual collection need
not update Julia's adaptive target like an automatic collection.

## 6. Tests and benchmark acceptance

Use existing dashboard views to compare transition durations, GC pauses and
the cost of the three policy events. Test predictors and decision rules against
internal state directly, not by reconstructing them from dashboard traces.

Use rank-local durations and logical transition IDs, not unaligned absolute
clocks. Never add child durations to inclusive parents. A reduction can
include waiting for earlier imbalance; its duration is not pure network cost.

### Test matrix

| Level | Checks |
| --- | --- |
| Settings | Defaults, partial overrides, invalid inputs, copy semantics |
| Unit | Budget arithmetic, caps, forecasts, unknown data, hysteresis, resets |
| Memory | Desktop without Slurm, node-local broadcast, invalid readings |
| Runtime | Missing symbols, persistent ceiling, enable at shutdown |
| MPI | Zero, one or many requesters, mixed requests, empty local work |
| Lifecycle | One rank, copies, restart, sequential runs, repeated shutdown |
| Events | Three labels, nesting, numbering and existing HDF5 round trip |

Inject local requests and synthetic snapshots for deterministic MPI tests.
Assert identical decision sequences on all ranks. Separately exercise actual
collections in isolated Julia processes. Compare model results against the
reference with identical seeds. Exercise supported Julia versions, including
one without automatic full sweep control. Run with instrumentation on and off.

### Benchmark protocol and decision

Use `GCSettings` to sweep individual parameters without changing Vahana.
Record the complete settings and strategy in the benchmark harness, not
in the instrumentation schema. Start each memory safety factor trial in
fresh MPI processes because the ceiling persists. Use matched settings for
`:full` and `:both`, then validate promising defaults on other workloads.

1. Repeat `:off`, `:full` and `:both` with matched hardware, rank placement,
   Julia version, GC threads, input and seeds. Alternate run order. Include
   single-node and multi-node cases, different ranks per node, both balanced
   and skewed partitions, and allocation-heavy neighborhood searches.
2. Measure end-to-end wall time and steady-state time separately. Use the
   slowest rank's elapsed workload time for each repetition. Report median
   and spread, startup cost, transition tails, GC pause time, policy event
   durations and MPI wait. Report peak memory when available from system
   tools or a scheduler. Do not infer sweep counts from pause times.
3. Repeat with tracing disabled. If cost attribution is unclear, benchmark
   a decision-only reduction and a ceiling-only configuration as diagnostic
   controls, not additional user-facing modes.
4. Select a default only if results are reproducible, simulation results are
   unchanged and memory use is acceptable. Keep `:off` otherwise. Consider
   fully disabling automatic GC only as a separate later experiment if
   unscheduled minor pauses still dominate and memory safety can be addressed.

## Reference material

- [Julia GC heuristics](https://docs.julialang.org/en/v1/devdocs/gc/)
- [Julia 1.12.6 stock collector][stock]
- [GC control interface][interface]
- [Counter definitions][timing]
- [SystemsOfSystems GC policies][policies]

[stock]: https://github.com/JuliaLang/julia/blob/v1.12.6/src/gc-stock.c
[interface]: https://github.com/JuliaLang/julia/blob/v1.12.6/src/gc-interface.h
[timing]: https://github.com/JuliaLang/julia/blob/v1.12.6/base/timing.jl
[policies]: https://github.com/Gradient-Aerospace/SystemsOfSystems.jl/pull/119
