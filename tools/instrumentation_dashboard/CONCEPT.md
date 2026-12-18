# Vahana instrumentation dashboard: concept

## Goal and navigation

A local Dash application for exploring instrumentation directly from HDF5. The
left sidebar switches between **Traces**, **Filters**, **Initialization**,
**Plots**, **Scaling**, **Timelines**, **Explorer**, **Events** and **Agents**.
The Traces page
selects one or two runs for all pages. Active-run state is local to the
browser, not shared between users.

The directory field accepts a server-local path. **Browse directories** stays
open while navigating parent and child folders. **Rescan** finds files with
`/instrumentation/events`. Trace selection and scanning are limited to the
server filesystem; this is a trusted local development tool, not a public file
browser. Both selectors may point to the same trace.

## Run comparison

The Traces page compares the selected files independently of plot filters.
Full run uses all events, Initialization uses setup and init, and Simulation
uses apply and mapreduce. Each scope counts ranks with recorded events.
Wall time is the maximum rank-local span including gaps. Barrier share uses
regular barrier time divided by the sum of those spans. GC share uses the
sum of measured outermost durations instead, excluding unmeasured gaps.
Only outermost events contribute inclusive GC, compiler and allocation
counters. Missing counters invalidate the metric. Allocations are cumulative
Julia bytes, not retained memory. Recompilation is included in compilation.
Send time includes complete all-to-all, all-gather and all-reduce calls,
including waiting and receiving. Sent bytes are recorded buffer volumes,
not network traffic. Deltas are Trace 2 minus Trace 1; shares use percentage
points. Relative changes are omitted for a zero baseline.

## Memory

The Memory page uses the active trace, independently of plot filters. After
`apply!`, each recorded rank contributes a Julia heap estimate. The heap plot
shows the median and range of available rank samples and can overlay individual
ranks. This is GC-managed heap, not resident memory or allocation volume.
Available physical RAM is recorded once per node and is not constrained by the
job's memory limit. The dashboard plots selected nodes separately, starting
with up to eight, rather than summing them. Both plots use transition numbers
and make no claim that ranks or nodes were sampled at the same instant. Old
traces without `/instrumentation/apply_memory` still show MPI shared memory.

The MPI shared-memory plots show allocated and freed bytes per transition for
MPI shared windows requested by Vahana. This is reserved capacity including
spare slots, not resident memory or MPI's internal transport buffers. Each
rank records only its own segment, so shared views do not multiply counts.
For capacity and peak measurements, keep instrumentation on from before
initialization through the measured period. The dashboard hides those
metrics if initialization is missing for any recorded rank or an unmatched
free is observed. Rank peaks include transient windows; they cannot be
summed into a simultaneous run-wide peak. The reserved series instead sums
rank balances at transition boundaries without aligning rank-local clocks.

## Experiment selection

Filename grammar: `<experiment>-nodes<N>-tasks<T>[-key-value…][_job].h5`.
The experiment name may contain hyphens. Node and task counts are required
integers. The optional trailing numeric job ID identifies repeat runs rather
than an experiment parameter. Parameter names must be distinct; additional
names and values are single hyphen-delimited tokens. A missing parameter is
shown as **Not set**. Split rank files are represented by their combined path
when available. **All files · manual** also lists the individual rank files
and names outside this grammar.

Choose one varying parameter. Both trace selectors use the same values for
every other parameter. Changing the varying parameter favors configurations
with multiple available values. Changing a shared field keeps that choice
and matches as many remaining fields as the available files permit. The
resolved filenames appear below the controls. **No second trace** turns off
comparison and switches all single-run views back to Trace 1.

On analysis pages, the same trace controls dock below the sidebar navigation
on desktop viewports (at least 981 by 360 CSS pixels). Navigation and a long
list of shared parameters scroll independently, leaving the trace pickers
visible. On narrower or very short viewports, the controls stay above the
analysis in the main pane. To change the directory, experiment, or comparison
parameter, use **Traces**.

## Data and performance

`fast_reader.py` reads compound datasets in bounded chunks and decodes string
and enum columns vectorially. It uses enum attributes when present and legacy
fallbacks otherwise. Missing `step` is represented as `-1`; missing GC data is
represented as unavailable, not measured zero. Ranks come from the dataset,
partition attributes, or per-rank filenames. `dashboard.py` caches a bounded
number of dataframes and phase aggregates by path, file size and modification
time; filtering and page switches do not reread unchanged files. Cache is
process-local, not persistent across restarts or shared between workers. The
browser stores the directory, experiment, varying parameter, trace paths and
active trace locally and restores the selection when the files still exist.

## Filters and plots

The Filters page holds transition, phase and rank selection tables and the
step filter; the Plots page holds both plots and the first plot's duration mode.
All phases start selected. Controls remain mounted while hidden so selections
persist when switching pages. Plots, timelines, event rows and the agent plot
are only computed on their respective pages. With two traces, **Table values**
switches all three tables and their selected totals from **Active trace** to **Δ**
or **Δ %** without changing row IDs or filters. Comparisons subtract Trace 1
from Trace 2, regardless of the active trace, matching by phase, transition
name or numeric rank ID. Unmatched rows and missing measurements have no delta.
Shares use percentage points in **Δ** only; a zero baseline has no **Δ %**.
Totals compare separately aggregated values for the same selection; the traces
can have different numbers of measured ranks or calls. Deltas are computed
before rounding.

Each table has a non-selectable selected-total row beneath it. The transition
total sums per-transition mean and maximum phase times; individual maxima may
occur in different calls. All three tables recompute
GC, compilation and recompilation shares from the underlying measurements:
total counter time divided by total rank-local phase duration. Recompilation
is included in compilation. Missing observations invalidate the corresponding
share, not the other counters or the duration.
The rank filter affects the rank-phase and agent plots only; the step comparison
and transition/phase table metrics still use all ranks. Rank metrics cover the
selected phases, transitions and steps. The rank list remains that of the
active trace. For each rank, phase durations are summed per call and averaged
over recorded calls. The rank summary averages the
selected rank means; all shares remain weighted by rank-local phase duration.

The transition table contains the union of names from the selected traces;
multiple rows can be selected and **Select all** restores all rows. Timing,
call count and shares refer to the selected phases; the communication columns
are explicitly **whole-apply**, not phase-specific.
One call's phase duration is the maximum across ranks; mean/max aggregate those
call values. Mean apply barrier time is the sum of recorded apply-context
barrier event durations per call and rank, averaged over calls and ranks; it
covers the entire apply regardless of phase selection, and missing barrier
events count as zero. The transition total sums the displayed per-transition
barrier means. GC share is the sum of rank-local phase GC time divided by the
sum of rank-local phase duration. Communication sums recorded send/receive
bytes across ranks and apply events and is not guaranteed physical network
traffic. Missing measurements are displayed as unavailable.

The step plot shows one or two runs. If all individual phases are selected,
it takes the maximum `apply_total` across ranks per selected call. Otherwise,
it sums selected phase durations per call and rank, then takes the maximum of
those sums across ranks. Calls are summed per step and optionally accumulated
across steps. Explicit barrier events are absent from phase sums; synchronizing
phases can still include waiting. These values are not necessarily the
wall-clock duration of an entire step. The transition and phase tables filter
both plots; the step filter applies to all table metrics and the phase plot,
but not to the step comparison.

A single control selects compilation (default), recompilation, GC or no
counter for both plots. Dashed step lines use the same aggregation as duration
but take the maximum counter independently per call. That rank can differ from
the longest-running rank. These lines are not additive or an estimate of
runtime without compilation. Missing measurements leave gaps; a cumulative
counter stays unknown after the first missing contribution.

The rank phase plot sums the selected individual phases for the active trace.
Real barriers are excluded. Pre-transition and Post-transition buttons select
fixed sets of individual phases; unlike the former derived pre/post aggregates,
they include synchronizing phases and can include rank waiting. Do not select
overlapping nested phases when interpreting a sum as elapsed time. A selected
step uses transition names as 45-degree axis labels; otherwise the axis uses
steps for one transition and transition numbers for multiple transitions. The step
field accepts `all`, a single step or inclusive ranges such as `5-7`;
for multiple steps, tick labels include step and transition name. Hatching
is capped at the bar height. Hover for total duration and all uncapped timing
counters. Missing counters have no hatching and are marked unavailable.

## Initialization

Only `setup` and `init` contexts are considered. Step numbers and transition
IDs are not reliable initialization boundaries. The shared rank filter applies;
selecting all ranks means all available ranks in each trace. Overview and
breakdown compare both traces. Tables, distribution and details below them
use the active trace. The recorded span includes gaps between the earliest
start and latest end on each rank. Only explicit `model_setup` and
`init_total` events provide measured totals. Each overview time is a separate
maximum over ranks. Partition work sums graph, compute and remapping on each
rank first. Volume is the sum of recorded bytes, not physical network traffic.

The breakdown splits model setup, finish initialization and distribution into
non-overlapping outer phases, retaining a wrapper itself if it has no children.
The detail timeline shows nested operations and type names. Containment is
inferred from rank-local timestamps; equal intervals are ambiguous. Solid
Other intervals are wrapper gaps with no independent GC or compiler counters.
Blank intervals outside recorded spans are not assigned to a phase. A single
barrier label covers regular barriers, including legacy names. Diagnostic
barriers remain distinguishable. Hatching follows the timeline conventions.

Type duration and compiler time come from `sendagents` and `sendedges`.
Item and byte counts use `agent_init_alltoallv` and `edge_add_alltoallv`
only. The max/mean ratio is undefined for zero mean received items. An absent
payload event leaves a gap, not an inferred zero.

## Strong scaling

**Scaling** appears if at least one selected trace belongs to a family with
multiple nominal rank counts (`nodes × tasks`). Families require the same
experiment name and identical values of every other parameter. Manual mode
can compare families from different experiments. Selecting two members of
one family marks both files on one curve. The results use the actual number
of recorded ranks; a discrepancy with the filename is flagged.

Each plotted time is a mean over matching steps, using the step plot's sum
of maximum rank durations per call. Phase, transition and step filters apply.
Selecting all ranks means all available ranks on each run; a subset is matched
by rank ID, so times then describe only the sampled ranks. Missing matches
are reported, not counted as zero. The x-axis remains the run's full size.

Lines connect medians at equal rank counts. Every file remains a separate
point and table entry, including repeats and different node placements.
Speedup uses the median time at the smallest matching rank count as baseline.
Parallel efficiency divides speedup by the rank-count ratio. Both require
positive timings and matching call counts by step and transition name.
A fixed problem size is assumed, not inferred from the events. A bounded
process-local cache stores summaries keyed by file signature and filters.

## Timeline explorer

Explorer shows one trace at a time. The overview uses the global transition,
step and rank filters. Each column represents a call, except in Compact
Timeline mode. Relative duration divides apply duration by the median across
selected ranks for that call. Missing calls and zero medians leave gaps.
Only the selected-phase metric uses the phase filter in the overview.
The compact timeline samples 1,200 equally spaced bin centers over the longest
rank-local span. It shows the enclosing apply caller, not nested activity.
Short calls can disappear. Time starts at each rank's first selected call.

Click cells or use the local picker to select detail ranks. The four ranks
with the longest total selected apply time are initially shown. Presets and
sorting use that same total, independent of the displayed metric. Details use
the global phase filter and the original timeline renderer. To keep the page
responsive, narrow the selection if it exceeds 12 ranks or 40,000 apply events.
The original Timelines page has no such limits.

## Timelines and events

The Timelines page shows one combined event timeline per selected trace for
all steps and transitions selected by the shared filters. The filter tables are
configured from the active trace, so those selections also limit the other trace.
Time is aligned to the first selected apply separately for each rank and trace;
the timelines do not share a synchronized clock. The gray `apply_total`
interval in the detail chart is context, not a selected phase; uncovered time
is not necessarily idle. Narrower bars show nesting inferred from the visible
intervals on each rank; identical intervals may be ambiguous. Short events are
also bars and can be inspected by zooming in. Hatching shows GC (default),
compilation or recompilation at the right edge, not its actual timing.
Hatching is capped at the bar width; tooltips show uncapped measurements.
Missing measurements are identified in tooltips and have no hatch.

Starting with format 9, compiler counters measure process-wide Julia compiler
activity while the event was open, not necessarily work caused by the event.
Compilation includes recompilation. Parent events include their children's
counters. Do not sum nested events or subtract these counters from wall time.
Explorer's compiler heatmaps use only `apply_total` per rank and call, and
select the same counter for detail hatching. Missing fields and negative
sentinels yield gaps, while a measured zero remains zero.

The Events page provides a server-paginated, sortable event table. The shared
step, transition, phase and rank filters apply to both pages. When every phase
and transition is selected, all event types (including initialization events)
are included. For a phase subset, selected phase intervals and fully contained
apply-context events are included, compared only within the same rank and
transition. Event start and end are shown in milliseconds relative to the
earliest start among all currently filtered events (not just the current page).
Clocks are rank-local, so this offset does not synchronize ranks. Duration,
GC pause and compiler times are in milliseconds. Agent ns and 128-bit split
fields are displayed as text to preserve integer precision. Thousands are
grouped with commas; sorting uses the underlying unformatted values.

## Agents

The Agents page uses the active trace and provides transition and agent-type
selectors. The bar chart displays rank-local live agent counts from
`transition.items` at apply entry, not allocated storage slots.

## Limitations

- Step `-1` is the missing-value sentinel, so traces without model-provided
  steps do not have a meaningful step time series.
- HDF5 changes are detected using each selected file's size and modification
  time. The browser lists concrete files and identifies multi-file rank groups
  when rank metadata and filename suffixes agree. Selecting one rank file reads
  only that file; select the group entry to load its siblings.
- The reader's legacy enum fallback reflects the old dashboard mapping. New
  files should supply enum attributes. Unexpected schemas are reported in the
  UI; absent GC is not fabricated.
- Per-rank clocks do not share a common origin. Do not compare raw timestamps
  across ranks or infer idle time from uninstrumented gaps.
