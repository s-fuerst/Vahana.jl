using Vahana
using MPI
using Random

suppress_warnings(true)

struct A1
    # Position in the continuous domain.
    pos::NTuple{2, Float64}
    # Value changed by the standard transitions.
    x::Int64
end

struct E1 end

position(a) = a.pos
projection(a) = a.x
no_projection(a) = error("Zero-byte projection must not run")

# Count callbacks on each rank so successful checks cannot be vacuous.
const visits = Dict(name => 0 for name in (
    :dense, :sparse, :auto, :projected, :ids,
))

function first_step(a, id, sim)
    A1(a.pos, a.x + 1)
end

function second_step(a, id, sim)
    A1(a.pos, a.x * 2)
end

function check_geometry(sim, id, name)
    ids = collect(geom_neighborids(sim, id, name))
    states = collect(geom_neighborstates(sim, id, name))
    pairs = collect(geom_neighbors(sim, id, name))
    @assert !isempty(ids)
    @assert pairs == collect(zip(ids, states))
    visits[name] += 1
    nothing
end

function dense_query(a, id, sim)
    check_geometry(sim, id, :dense)
end

function sparse_query(a, id, sim)
    check_geometry(sim, id, :sparse)
end

function auto_query(a, id, sim)
    prepared = sim.geom_neighborhoods.auto.prepared
    @assert prepared isa Vahana.NodeCellSparsePrepared
    check_geometry(sim, id, :auto)
end

function random_projected(a, id, sim)
    ids = collect(random_neighborids(sim, id, :projected))
    states = collect(random_neighborstates(sim, id, :projected))
    pairs = collect(random_neighbors(sim, id, :projected))
    @assert length(ids) == 3
    @assert pairs == collect(zip(ids, states))
    visits[:projected] += 1
    nothing
end

function random_ids(a, id, sim)
    ids = random_neighborids(sim, id, :ids)
    @assert length(ids) == 3
    visits[:ids] += 1
    nothing
end

if mpi.size != 3 || mpi.shmsize != 3
    error("Run with three MPI ranks on the same node")
end

exists = MPI.Allreduce(ispath("h5"), |, mpi.comm)
if exists
    error("Run in a fresh directory without an h5 directory")
end
MPI.Barrier(mpi.comm)

# The standard trace has exactly two applies and no init events.
types = ModelTypes()
register_agenttype!(types, A1)
register_edgetype!(types, E1)
model = create_model(types, "Dashboard standard")
sim = create_simulation(model; filename="InstrumentationExample")
add_agents!(sim, [A1((Float64(i), 1.0), i) for i in 1:50])
finish_init!(sim)
enable_instrumentation(true)
apply!(sim, first_step, A1, [A1], [A1, E1])
apply!(sim, second_step, A1, [A1], [A1, E1])
enable_instrumentation(false)
write_instrumentation(sim)
finish_simulation!(sim)

# One neighborhood per apply isolates its preparation and release events.
types = ModelTypes()
register_agenttype!(types, A1)
register_edgetype!(types, E1)

definition = GeometricNeighborhood(
    ContinuousSpace(((0.0, 100.0), (0.0, 100.0))), A1, A1;
    position_func=position, radius=5.0, project=projection,
)

# More than 1,000,000 cells triggers layout selection at preparation.
auto_definition = GeometricNeighborhood(
    ContinuousSpace(((0.0, 1100.0), (0.0, 1100.0))), A1, A1;
    position_func=position, radius=1.0, project=projection,
)

register_geom_neighborhood!(types, :dense, definition;
                            backend=NodeSharedCellList(cell_index=:dense))
register_geom_neighborhood!(types, :sparse, definition;
                            backend=NodeSharedCellList(cell_index=:sparse))
register_geom_neighborhood!(types, :auto, auto_definition;
                            backend=NodeSharedCellList(cell_index=:auto))

register_random_neighborhood!(types, :projected, A1;
                              count=3, project=projection, cache=true,
                              rng=MersenneTwister(100 + mpi.rank))
register_random_neighborhood!(types, :ids, A1;
                              count=3, project_type=Nothing,
                              project=no_projection,
                              rng=MersenneTwister(200 + mpi.rank))

model = create_model(types, "Dashboard neighborhoods")
sim = create_simulation(model; filename="InstrumentationNeighborhoods")
add_agents!(sim, [A1((Float64(i), 1.0), i) for i in 1:50])
finish_init!(sim)
enable_instrumentation(true)
apply!(sim, dense_query, A1, [A1], []; neighborhoods=:dense)
apply!(sim, sparse_query, A1, [A1], []; neighborhoods=:sparse)
apply!(sim, auto_query, A1, [A1], []; neighborhoods=:auto)
apply!(sim, random_projected, A1, [A1], []; neighborhoods=:projected)
apply!(sim, random_ids, A1, [A1], []; neighborhoods=:ids)
enable_instrumentation(false)

@assert all(count > 0 for count in values(visits))
println("rank ", mpi.rank, " callback counts: ", visits)
events = sim.instrumentation.events
for label in (Vahana.EL_cell_publish, Vahana.EL_random_shared_publish)
    publications = filter(e -> e.label == label, events)
    @assert !isempty(publications)
    for parent in publications
        nested = count(events) do e
            e.label == Vahana.EL_barrier &&
                e.kind == Vahana.EK_barrier &&
                e.transition_nr == parent.transition_nr &&
                e.start_ns >= parent.start_ns &&
                e.start_ns + e.dur_ns <= parent.start_ns + parent.dur_ns
        end
        @assert nested == 1
    end
end
write_instrumentation(sim)
finish_simulation!(sim)
