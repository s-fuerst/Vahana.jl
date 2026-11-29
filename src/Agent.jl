# The overall AgentID is composed of three parts:
#
# - The TypeID by which the AgentType of the agent can be determined.
#
# - The ProcessID, which in the rank on which the agent is currently managed.
#
# - The AgentNr is the index of the vectors where agent specific
#   information is stored. Those indices can be reused when an agent dies
#   (see AgentReadWrite.reusable), so at different times different agents
#   can have the same AgentNr (and even AgentID).
#
# In this implementation these three values are packed into a single
# UInt64, but since the construction of the AgentID and the
# determination of the TypeID, ProcessID and AgentNr from the AgentID
# is always done using the interface defined below, this could also be
# changed to a tuple, for example (and this was also tested during
# development, but the implementation found here had a noticeable
# performance advantage and a better memory usage). It's also possible
# to change the number of bits used for the different parts by adjusting
# the following BITS_ values.

export AgentID, ProcessID#, AgentNr

export add_agent!, add_agents!, add_agent_per_process!
export agentstate, agentstate_flexible
export all_agents, all_agentids

export num_agents

const TypeID = UInt8
const BITS_TYPE = 8
const MAX_TYPES = 2 ^ BITS_TYPE

"""
    ProcessID

The rank on which the agent is currently managed.
"""  
const ProcessID = UInt32
const BITS_PROCESS = 20

const AgentNr = UInt64
const BITS_AGENTNR = 36

""" 
     AgentID

The AgentID is a combination of different (Vahana internal)
information about an agent, like e.g. the position where the agent
state is stored. It's important to understand that at different times
different agents can have the same agent id, therefore those ids can
not be used to identify an agent a simulation run. If you need this,
you must add an field to the agent state and create an unique value for
this field in the agent constructor by yourself.
"""
const AgentID = UInt64

@assert round(log2(typemax(TypeID))) >= BITS_TYPE
@assert round(log2(typemax(ProcessID))) >= BITS_PROCESS
@assert round(log2(typemax(AgentNr))) >= BITS_AGENTNR
@assert round(log2(typemax(AgentID))) >= BITS_TYPE +
    BITS_PROCESS + BITS_AGENTNR 

const SHIFT_TYPE = BITS_PROCESS + BITS_AGENTNR
const SHIFT_RANK = BITS_AGENTNR

function agent_id(typeID::TypeID, rank::Int64, agent_nr::AgentNr)::AgentID
    @mayassert typeID <= 2 ^ BITS_TYPE
    @mayassert rank <= 2 ^ BITS_PROCESS
    @mayassert agent_nr <= 2 ^ BITS_AGENTNR "agent_nr $(agent_nr) is too big"
    AgentID(typeID) << SHIFT_TYPE +
        rank << SHIFT_RANK +
        agent_nr
end

function agent_id(typeID::TypeID, agent_nr::AgentNr)::AgentID
    agent_id(typeID, mpi.rank, agent_nr)
end


const process_mask = (2 ^ BITS_PROCESS - 1) << BITS_AGENTNR 
remove_process(agentID::AgentID) = ~process_mask & agentID

# there are other agent_id functions specialized for each AgentType constructed
# via the construct_agent_methods with the signature
# agent_id(sim::$simsymbol, agent_nr, ::Type{$T})

function type_nr(id::AgentID)::TypeID
    id >> SHIFT_TYPE
end

function type_nr(sim, dt::DataType)::TypeID
    for (i, t) in enumerate(sim.typeinfos.nodes_types)
        if t == dt
            return TypeID(i)
        end
    end
    TypeID(0)
end

function type_of(sim, id::AgentID)
    sim.typeinfos.nodes_types[type_nr(id)]
end

function process_nr(id::AgentID)::ProcessID
    (id >> SHIFT_RANK) & (2 ^ BITS_PROCESS - 1)
end

function node_nr(id::AgentID)
    fld(process_nr(id), mpi.shmsize)
end

function agent_nr(id::AgentID)::AgentNr
    id & (2 ^ BITS_AGENTNR - 1)
end

@assert agent_id(TypeID(3), AgentNr(1)) |> type_nr == 3
@assert agent_id(TypeID(3), AgentNr(1)) |> agent_nr == 1

"""
    add_agent!(sim, agent::T)::AgentID

Add a single agent of type T to the simulation `sim`.

T must have been previously registered by calling
[`register_agenttype!`](@ref).

`add_agent!` returns a new AgentID, which can be used to create edges
from or to this agent until [`finish_init!`](@ref) is called (in the
case that `add_agent!` is called in the initialization phase), or until
the transition funcion is finished (in the case that `add_agent!` is
called in an [`apply!`](@ref) callback). Do not use the ID
for other purposes, they are not guaranteed to be stable.

See also [`add_agents!`](@ref), [`add_edge!`](@ref) and [`add_edges!`](@ref)

"""
function add_agent!(::Simulation, agent)
    if typeof(agent) == DataType
        error("""
`add_agent!(sim, agent)` is called with a DataType as value for `agent`. 
Maybe you forgot the `()` behind the DataType?
""")
    else
        error("""
`add_agent!(sim, agent)` is called for the unregistered type $(typeof(agent))
    """)
    end
end


"""
    add_agents!(sim, agents)::Vector{AgentID}

Add multiple agents at once to the simulation `sim`.

`agents` can be any iterable set of agents, or an arbitrary number of
agents as arguments. 

The types of the agents must have been previously registered by
calling [`register_agenttype!`](@ref).

`add_agents!` returns a vector of AgentIDs, which can be used to
create edges from or to this agents before [`finish_init!`](@ref) is
called (in the case that `add_agents!` is called in the initialization
phase), or before the transition funcion is finished (in the case that
`add_agents!`  is called in an [`apply!`](@ref) callback). Do
not use the ID for other purposes, they are not guaranteed to be stable.

See also [`add_agent!`](@ref), [`register_agenttype!`](@ref),
[`add_edge!`](@ref) and [`add_edges!`](@ref)

"""
function add_agents!(sim, agents) 
    [ add_agent!(sim, a) for a in agents ]
end

function add_agents!(sim, agents...) 
    [ add_agent!(sim, a) for a in agents ]
end

"""
    agentstate(sim, id::AgentID, ::Type{T})

Returns the state of an agent of type T.

In the case where the type T is not determinable when writing the code
(e.g. since there may be edges between agents of different types, the
function [`edges`](@ref) may also return agentIDs of different agent types),
[`agentstate_flexible`](@ref) must be used instead.

!!! warning 

    if agentstate is called with a Type{T} that does not match the
    type of the agent with `id` and the vahana assertions are disabled via
    [`enable_asserts`](@ref), then it is possible that the state of
    an incorrect agent will be returned. When the assertions are active,
    there is a runtime check that the agent with the ID `id` has indeed
    the type T.
"""
function agentstate(::Simulation, ::AgentID, ::Type{T}) where T end

"""
    agentstate_flexible(sim, id::AgentID)

Returns the state of an agent with the `id`, where the type of the
agent is determined at runtime. If the type is known at compile time,
using [`agentstate`](@ref) is preferable as this improves performance.
"""
agentstate_flexible(sim, id::AgentID) =
    agentstate(sim, id, sim.typeinfos.nodes_id2type[type_nr(id)])


"""
    all_agents(sim, ::Type{T}, [all_ranks=true]; statemapfunc = identity)

This function retrieves a vector of the states for all agents of type T of the
simulation `sim`.

The `all_ranks` argument determines whether to include agents from all
ranks or just the current rank in parallel simulations. When
`all_ranks` is `true`, the function returns a vector of all agent
identifiers across all ranks.

To minimize the message transfer between ranks, the `statemapfunc` can
be used to extract the needed part of the agent state.

The states and IDs of the agents returned by `all_agents` and
[`all_agentids`](@ref) are in the same order.

!!! info

    `all_agents` cannot be called within a transition function if the 
    argument `all_ranks` is set to true.

See also [`all_agentids`](@ref), [`add_agents!`](@ref) and [`num_agents`](@ref).
"""
function all_agents(sim, ::Type{T}, all_ranks = true;
             statemapfunc = identity) where T
    @mayassert (! sim.intransition) || all_ranks == false """
    all_agents with all_ranks == true can not be called within a transition function
    """
    @assert fieldcount(T) > 0 """\n
        all_agents can be only called for agent types that have fields.
        To get the number of agents, you can call num_agents instead.
    """
    states = sim.initialized ?
        simfield(sim, T).read.state : 
        simfield(sim, T).write.state  

    living = if has_hint(sim, T, :Immortal, :Agent)
        map(statemapfunc, states)
    else
        died = sim.initialized ?
            simfield(sim, T).read.died :
            simfield(sim, T).write.died  

        [ statemapfunc(states[i]) for i in 1:length(died) if died[i] == false ]
    end

    if all_ranks && mpi.active
        join(living)
    else
        living
    end
end


"""
    all_agentids(sim, ::Type{T}, [all_ranks=true])

This function retrieves a vector of the current ids for all agents of type T of
the simulation `sim`. 

These ids are not stable and can change during parallel simulations,
e.g. by calling [`finish_init!`](@ref) (and hopefully in the future
through dynamic load balancing).

The `all_ranks` argument determines whether to include agents from all
ranks or just the current rank in parallel simulations. When
`all_ranks` is `true`, the function returns a vector of all agent
identifiers across all ranks.  

The states and IDs of the agents returned by [`all_agents`](@ref) and
`all_agentids` are in the same order.

!!! info

    `all_agentids` cannot be called within a transition function if the 
    argument `all_ranks` is set to true.

See also [`all_agents`](@ref), [`add_agents!`](@ref) and [`num_agents`](@ref).
"""
function all_agentids(sim, ::Type{T}, all_ranks = true) where T
    @mayassert (! sim.intransition) || all_ranks == false """
    all_agentids with all_ranks == true can not be called within a transition function
    """
    
    # we are only interessted in the states field to get the length
    # as this vector is also used for stateless agenttypes
    states = sim.initialized ?
        simfield(sim, T).read.state : 
        simfield(sim, T).write.state  

    l = if has_hint(sim, T, :Immortal, :Agent)
        [ agent_id(typeid(sim, T), AgentNr(i)) for i in 1:length(states) ]
    else
        died = sim.initialized ?
            simfield(sim, T).read.died :
            simfield(sim, T).write.died  

        [ agent_id(typeid(sim, T), AgentNr(i))
          for i in 1:length(died) if died[i] == false ]
    end
    if all_ranks
        join(l)
    else
        l
    end
end

"""
    num_agents(sim, ::Type{T}, [all_ranks=true])

If `all_ranks` is `true` this function retrieves the number of agents of type T
of the simulation `sim`. When it is set to `false`, the function will return the
number of agents managed by the process.

See also [`add_agents!`] and [`all_agents`](@ref).
"""
function num_agents(sim, ::Type{T}, sum_ranks = true) where T
    field = simfield(sim, T)
    attr = sim.typeinfos.nodes_attr[T]

    #    independent = :Independent in attr[:hints]

    local_num = if :Immortal in attr[:hints]
        # we can not just access the length of read.state, as for
        # types without field, we don't use the read.state vector
        field.nextid - 1
    else
        died = sim.initialized ? readdied(sim, T) : writedied(sim, T)
        count(!, values(died))
    end
    if sum_ranks 
        MPI.Allreduce(local_num, +, MPI.COMM_WORLD)
    else
        local_num
    end
end

# Count live local agents at a stable read-state boundary. The reusable
# slots of mortal types are kept in sync at finish_write!.
@inline function _local_live_agent_count(sim, T::DataType)
    field = simfield(sim, T)
    if :Immortal in sim.typeinfos.nodes_attr[T][:hints]
        Int64(field.nextid - 1)
    else
        Int64(length(field.read.state) - length(field.read.reuseable))
    end
end

"""
    add_agent_per_process!(sim::Simulation, agent::T) where T

Add a single agent of type `T` to each process in the simulation. This
function is designed to be used after initialization (when the
simulation is distributed to the different processes in a parallel
run) but outside of transition functions. It allows each process to
have its own dedicated agent, useful for tasks like random agent
selection or process-specific operations.

The function takes the simulation and the agent to be added as arguments. It
returns the `AgentID` of the agent created on the current process.

!!! warning 

    This function is not designed or optimized for adding many agents. Use
    it sparingly, typically to create a single agent per process for special
    purposes. For adding multiple agents, use the standard `add_agent!` or
    `add_agents!` functions within the appropriate simulation phases.

See also [`add_agent!`](@ref) and [`add_agents!`](@ref).
"""
function add_agent_per_process!(sim::Simulation, agent::T) where T
    # Check if the function is called correctly
    @assert sim.initialized """
    add_agent_per_process! can only be called after finish_init!"""

    @assert !sim.intransition """
    add_agent_per_process! cannot be called within a transition function"""

    prepare_write!(sim, [], true, T)
    # we fake that we a in a transition function, so that the assertion
    # in add_agent! does not trigger
    sim.intransition = true

    # Add agent on each process
    id = add_agent!(sim, agent)

    sim.intransition = false
    finish_write!(sim, T)

    # return only the id of the agent created on the process 
    id
end

