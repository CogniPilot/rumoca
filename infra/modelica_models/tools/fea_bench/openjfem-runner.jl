# SPDX-License-Identifier: Apache-2.0
using OpenJFEM
using JSON
using LinearAlgebra

BLAS.set_num_threads(1)
deck, element_arg = ARGS
elements = parse(Int, element_arg)

parse_start = time_ns()
model = redirect_stdout(stderr) do
    OpenJFEM.bdf_to_model(deck)
end
parse_seconds = (time_ns() - parse_start) * 1e-9
force = only(model["FORCEs"])
@assert Int(force["GID"]) == elements + 1 && force["Mag"] == Float64(Float32(0.1)) && force["Dir"] == [0, 1, 0]

function respond(load)
    force["Mag"] = Float64(Float32(load))
    result = redirect_stdout(stderr) do
        OpenJFEM.solve_model(model)
    end
    @assert result["sol_type"] == 101
    subcase = only(result["subcases"])
    u = subcase["raw_displacement"]
    tip_base = 6 * (result["id_map"][elements + 1] - 1)
    reaction = only(filter(row -> row["grid_id"] == 1, subcase["spc_forces"]))
    println(JSON.json((
        values = [u[tip_base + 2], u[tip_base + 6], reaction["r3"]],
        parse_seconds = parse_seconds,
        solve_seconds = result["timings"],
        case_seconds = subcase["wall_seconds"],
        backend = result["backend"],
        formulation = result["formulation"],
    )))
    flush(stdout)
end

respond(0.1)
for line in eachline(stdin)
    line == "close" && break
    respond(parse(Float64, line))
end
