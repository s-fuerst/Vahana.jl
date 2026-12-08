function node_cell_fixture_input(
    cells::Vector{Dict{UInt64,Vector{R}}},
) where {R}
    input = Vahana.NodeCellLocal(R)
    for typed_cells in cells, (key, records) in typed_cells, record in records
        Vahana._node_cell_push_local!(input, key, record)
    end
    input
end

node_cell_fixture_pack(cuts, cells) =
    Vahana._node_cell_pack_local!(cuts, node_cell_fixture_input(cells))
