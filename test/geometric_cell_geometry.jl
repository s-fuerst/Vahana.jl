module GeometricCellGeometryTests

using Test
using StaticArrays: SVector
using Vahana: GridSpace, GridCellGeometry, _grid_cell_key

@testset "Grid cell geometry" begin
    space = GridSpace(((1, 7), (-2, -2)); periodic=(true, false))
    geometry = GridCellGeometry(space, 3.0)
    @test geometry.site_counts == (7, 1)
    @test geometry.cell_counts == (2, 1)
    @test (@inferred _grid_cell_key(geometry, SVector(Int8(4), Int8(-2)))) === UInt64(0)
    @test _grid_cell_key(geometry, SVector(5, -2)) === UInt64(1)
    @test _grid_cell_key(geometry, SVector(7, -2)) === UInt64(1)

    hundred_positions = GridSpace(((1, 100),))
    @test GridCellGeometry(hundred_positions, 0.2).cell_counts == (100,)

    eight_positions = GridSpace(((1, 8),))
    @test GridCellGeometry(eight_positions, 2.0).cell_counts == (4,)
    @test GridCellGeometry(eight_positions, nextfloat(2.0)).cell_counts == (3,)
    @test GridCellGeometry(eight_positions, 20.0).cell_counts == (1,)

    limit = Int64(1) << 30
    space_at_limit = GridSpace(((-limit, limit - 1),))
    geometry_at_limit = GridCellGeometry(space_at_limit, 1.0)
    @test geometry_at_limit.site_counts == (2 * limit,)
    @test geometry_at_limit.cell_counts == (2 * limit,)
    @test _grid_cell_key(geometry_at_limit, SVector(-limit)) === UInt64(0)
    @test _grid_cell_key(geometry_at_limit, SVector(limit - 1)) === UInt64(2 * limit - 1)
    @test_throws ArgumentError GridCellGeometry(GridSpace(((-limit - 1, 0),)), 1.0)
    @test_throws ArgumentError GridCellGeometry(GridSpace(((0, limit),)), 1.0)

    ordered = GridCellGeometry(GridSpace(((0, 3), (0, 2))), 1.0)
    @test (@inferred _grid_cell_key(ordered, SVector(1, 2))) === UInt64(9)

    # These axis lengths multiply to 2^64 - 1.
    counts = (3, 5, 17, 257, 641, 65_537, 6_700_417)
    upper = map(n -> n - 1, counts)
    full_grid = GridCellGeometry(GridSpace(map(n -> (0, n), upper)), 1.0)
    max_key = typemax(UInt64) - UInt64(1)
    @test full_grid.max_cell_id === max_key
    @test _grid_cell_key(full_grid, SVector(upper)) === max_key

    last = (Int64(1) << 30) - 1
    @test_throws ArgumentError GridCellGeometry(
        GridSpace(((0, last), (0, last), (0, 15))), 1.0,
    )
    @test_throws ArgumentError GridCellGeometry(
        GridSpace(((0, last), (0, last), (0, 16))), 1.0,
    )

    for invalid_size in (0.0, -1.0, Inf, NaN)
        @test_throws ArgumentError GridCellGeometry(space, invalid_size)
    end
end

using Vahana: ContinuousSpace, ContinuousCellGeometry, _continuous_cell_key

@testset "Continuous cell geometry" begin
    space = ContinuousSpace(((0.0, 8.0), (-2.0, 6.0)); periodic=(false, true))
    geometry = ContinuousCellGeometry(space, 2.0)
    @test geometry.cell_counts == (4, 4)
    @test geometry.widths == (2.0, 2.0)
    @test (@inferred _continuous_cell_key(geometry, SVector(2.0f0, 0.0f0))) === UInt64(5)
    @test _continuous_cell_key(geometry, SVector(prevfloat(2.0), -2.0)) === UInt64(0)
    @test _continuous_cell_key(geometry, SVector(8.0, -2.0)) === UInt64(3)
    @test _continuous_cell_key(geometry, SVector(8.0, 6.0)) === UInt64(3)

    hundred = ContinuousSpace(((0.0, 100.0),))
    @test ContinuousCellGeometry(hundred, 0.2).cell_counts == (500,)
    @test ContinuousCellGeometry(hundred, 200.0).cell_counts == (1,)
    @test_throws ArgumentError ContinuousCellGeometry(hundred, eps(Float64))
    @test_throws ArgumentError ContinuousCellGeometry(hundred, 0.0)

    inexact = ContinuousSpace(((Int64(0), (Int64(1) << 53) + 1),))
    @test_throws ArgumentError ContinuousCellGeometry(inexact, 1.0)

    unbounded_extent = ContinuousSpace(((-floatmax(Float64), floatmax(Float64)),))
    @test_throws ArgumentError ContinuousCellGeometry(unbounded_extent, 1.0)
end

end
