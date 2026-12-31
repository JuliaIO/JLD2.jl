using JLD2, Test

struct Foo2 end

@testset "isreconstructed" begin
    @test !JLD2.isreconstructed(Foo2)
    a = Foo2()
    @test !JLD2.isreconstructed(a)
    @test JLD2.isreconstructed(JLD2.ReconstructedPrimitive{:Test, UInt8}(1))
    @test JLD2.isreconstructed(JLD2.ReconstructedStatic{:Test, (:a, :b), Tuple{Int, Float64}}((; a=1, b=2.0)))
    @test JLD2.isreconstructed(JLD2.ReconstructedMutable{:Test, (:a, :b), Tuple{Int, Float64}}(Any[1, 2.0]))
end

@testset "Explicit rconvert for an older mutable layout" begin
    mktempdir() do dir
        savecode = raw"""
            using JLD2
            module Reconstruction691
                mutable struct Row
                    value::Vector{Int}
                end
                mutable struct Fallback
                    value::Vector{Int}
                end
                mutable struct Partial
                    value::Vector{Int}
                end
                mutable struct Ambiguous
                    other::Vector{Int}
                end
            end
            row = Reconstruction691.Row([42])
            partial = Reconstruction691.Partial([17])
            jldsave(ARGS[1]; row, rows=[row, row], fallback=Reconstruction691.Fallback([3]), partial,
                    ambiguous=Reconstruction691.Ambiguous([9]))
            """
        loadcode = raw"""
            using JLD2, Test
            module Reconstruction691
                mutable struct Row
                    value::Vector{Int}
                    metadata::Any
                end
                mutable struct Fallback
                    value::Vector{Int}
                    metadata::String
                end
                mutable struct Partial
                    value::Vector{Int}
                    metadata::String
                    Partial(value) = new(value)
                end
                mutable struct Ambiguous
                    other::Vector{Int}
                    metadata::String
                end
            end
            function JLD2.rconvert(::Type{Reconstruction691.Row}, x::JLD2.ReconstructedMutable{N,(:value,)}) where {N}
                row = Reconstruction691.Row(x.value, nothing)
                row.metadata = row
                return row
            end
            JLD2.rconvert(::Type{Reconstruction691.Partial}, x::JLD2.ReconstructedMutable{N,(:value,)}) where {N} =
                Reconstruction691.Partial(x.value)
            JLD2.rconvert(::Type{Reconstruction691.Ambiguous}, x) = error("ambiguous conversion")
            JLD2.rconvert(T, x::JLD2.ReconstructedMutable{N,(:other,)}) where {N} = error("ambiguous conversion")

            row = JLD2.load(ARGS[1], "row")
            @test row isa Reconstruction691.Row
            @test row.value == [42]
            @test row.metadata === row
            rows = JLD2.load(ARGS[1], "rows")
            @test rows[1] === rows[2]
            @test rows[1].metadata === rows[1]
            for firstkey in ("row", "rows")
                jldopen(ARGS[1], "r") do f
                    f[firstkey]
                    @test f["row"] === f["rows"][1] === f["rows"][2]
                end
            end

            fallback = JLD2.load(ARGS[1], "fallback")
            @test fallback isa JLD2.ReconstructedMutable
            @test fallback.value == [3]
            partial = JLD2.load(ARGS[1], "partial")
            @test partial isa Reconstruction691.Partial
            @test partial.value == [17]
            @test !isdefined(partial, :metadata)
            ambiguous = JLD2.load(ARGS[1], "ambiguous")
            @test ambiguous isa JLD2.ReconstructedMutable
            @test ambiguous.other == [9]
            """
        path = joinpath(dir, "older_layout.jld2")
        @test better_success(`$(julia_proj_cmd) -e $savecode $path`)
        @test better_success(`$(julia_proj_cmd) -e $loadcode $path`)
    end
end
