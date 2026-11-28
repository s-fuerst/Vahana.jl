export NodeSharedCellList

"""
    NodeSharedCellList(; cell_index=:auto)

Configure the published cell index: `:dense`, `:sparse`, or `:auto`.
The neighborhood definition supplies the target cell width and search radius.
"""
Base.@kwdef struct NodeSharedCellList <: GeometricBackend
    cell_index::Symbol = :auto
end

const NodeCellRegistration =
    GeometricRegistration{<:GeometricNeighborhood,NodeSharedCellList}

function geom_validate_backend(registration::NodeCellRegistration)
    (; definition, backend, project_type) = registration
    (; space, radius, cell_size) = definition

    if !(space isa Union{GridSpace,ContinuousSpace})
        throw(ArgumentError(
            "NodeSharedCellList requires GridSpace or ContinuousSpace.",
        ))
    end
    if !(isfinite(radius) && radius >= 0)
        throw(ArgumentError(
            "NodeSharedCellList requires a finite, nonnegative radius.",
        ))
    end
    if space isa ContinuousSpace && radius == 0
        throw(ArgumentError(
            "NodeSharedCellList requires a positive radius in ContinuousSpace.",
        ))
    end
    if !(isfinite(cell_size) && cell_size > 0)
        throw(ArgumentError(
            "NodeSharedCellList cell_size must be finite and positive.",
        ))
    end
    if !(backend.cell_index in (:dense, :sparse, :auto))
        throw(ArgumentError(
            "NodeSharedCellList cell_index must be :dense, :sparse, or :auto.",
        ))
    end
    if !(isconcretetype(project_type) && isbitstype(project_type))
        throw(ArgumentError(
            "NodeSharedCellList requires a concrete isbits projection type.",
        ))
    end

    if backend.cell_index === :dense
        geometry = _cell_geometry(definition)
        _node_cell_layout(backend, geometry.max_cell_id)

        # Check RAM once per shared-memory node, without a collective.
        if mpi.shmrank == 0
            try
                _check_dense_index_memory(
                    registration.name, geometry.max_cell_id,
                )
            catch exception
                if mpi.active
                    @error sprint(showerror, exception) rank=mpi.rank
                    MPI.Abort(mpi.comm, 1)
                end
                rethrow()
            end
        end
    end
    nothing
end

# Small addressable grids always use dense storage in :auto mode.
const _DENSE_ALWAYS_CELLS = 65_536

struct NodeCellStaticData{G}
    # Fixed cell geometry derived from the registered space and cell size.
    geometry::G
    # :dense or :sparse if fixed; :auto if the live agent count is needed.
    layout::Symbol
end

function geom_static_type(registration::NodeCellRegistration)
    space = registration.definition.space
    N = length(space.bounds)
    G = space isa GridSpace ? GridCellGeometry{N} : ContinuousCellGeometry{N}
    NodeCellStaticData{G}
end

function _cell_geometry(definition::GeometricNeighborhood)
    (; space, cell_size) = definition
    if space isa GridSpace
        GridCellGeometry(space, cell_size)
    else
        ContinuousCellGeometry(space, cell_size)
    end
end

function geom_static_data(registration::NodeCellRegistration)
    geometry = _cell_geometry(registration.definition)
    layout = _node_cell_layout(registration.backend, geometry.max_cell_id)
    NodeCellStaticData(geometry, layout)
end

# Resolve the layout when the fixed geometry is enough to decide. A remaining
# `:auto` means that preparation must count live agents of the registered
# neighbor types without applying the neighbor filter. This function does not
# inspect the population or available RAM.
function _node_cell_layout(backend::NodeSharedCellList, max_cell_id::UInt64)
    requested = backend.cell_index

    # The largest ID is zero-based: the offset vector needs max_cell_id + 2
    # entries, including the sentinel. Check the byte-size limit before
    # converting the ID to Int or adding to it.
    max_dense_id = UInt64(typemax(Int) ÷ sizeof(Int) - 2)

    if requested === :sparse
        :sparse
    elseif max_cell_id > max_dense_id
        if requested === :dense
            throw(ArgumentError(
                "Dense offsets are not addressable; use :sparse or increase " *
                "cell_size.",
            ))
        end
        :sparse
    else
        cell_count = Int(max_cell_id) + 1
        if requested === :dense || cell_count <= _DENSE_ALWAYS_CELLS
            :dense
        else
            :auto
        end
    end
end

# Call only after checking that the dense cell index is addressable.
function _check_dense_index_memory(
    name::Symbol,
    max_cell_id::UInt64,
    total_bytes::Integer=Sys.total_memory(),
    free_bytes::Integer=Sys.free_memory(),
)
    # One Int per cell plus the final sentinel.
    required_bytes = (Int(max_cell_id) + 2) * sizeof(Int)

    # A zero reading means the amount is unknown.
    if 0 < total_bytes < required_bytes
        throw(ArgumentError("""
        Geometric neighborhood '$name' cannot fit in RAM on this node with the
        current settings. It requires at least $required_bytes bytes, but this
        node reports only $total_bytes bytes of total RAM.
        Increase cell_size or set cell_index=:sparse.
        """))
    elseif free_bytes > 0 && required_bytes >= cld(free_bytes, 20)
        @warn """
        Geometric neighborhood '$name' may use a significant amount of memory
        on this node: at least $required_bytes bytes with the current
        settings, with $free_bytes bytes currently free.
        To reduce memory use, increase cell_size or set cell_index=:sparse.
        """
    end
    nothing
end

# Resolve an adaptive layout using the global live count of the registered
# neighbor types, before applying the neighbor filter. Fixed layouts are
# returned unchanged.
function _node_cell_layout(
    static_data::NodeCellStaticData, live_neighbor_count::Int,
)
    if static_data.layout === :auto
        # Static initialization has already checked that Dense is addressable.
        cell_count = Int(static_data.geometry.max_cell_id) + 1

        # At most four cells per agent, without multiplying the agent count.
        cld(cell_count, 4) <= live_neighbor_count ? :dense : :sparse
    else
        static_data.layout
    end
end

function geom_prepared_type(::NodeCellRegistration)
    throw(ArgumentError(
        "NodeSharedCellList cannot be used in create_model until index " *
        "construction is implemented.",
    ))
end
