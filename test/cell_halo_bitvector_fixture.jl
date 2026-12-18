using Test, Vahana, StaticArrays

import Vahana as BV

struct BVQuery
    # Position of the querying agent.
    pos::Tuple{Int}
end

struct BVValue
    # Position of the potential neighbor.
    pos::Tuple{Int}
    # Value used for filtering and projection.
    label::Int
end

struct BVEdge
    # Identifier of the selection edge.
    label::Int
end

"""
Create a fresh set of agent and edge registrations for halo tests.
"""
function bv_types()
    ModelTypes() |>
        register_agenttype!(BVQuery) |>
        register_agenttype!(BVValue) |>
        register_edgetype!(BVEdge)
end
