# SPDX-License-Identifier: Apache-2.0
mark(phase) = (println(stderr, "[phase] ", phase); flush(stderr))
mark("Julia script begins")
using OpenJFEM
using JSON
using LinearAlgebra
BLAS.set_num_threads(1)
mark("Packages loaded")
model = redirect_stdout(stderr) do
    OpenJFEM.bdf_to_model(only(ARGS))
end
mark("BDF parsed and built")
result = redirect_stdout(stderr) do
    OpenJFEM.solve_model(model)
end
mark("SOL 101 result recovered")
subcase = only(result["subcases"])
tip = only(filter(row -> row["grid_id"] == 33, subcase["displacements"]))
root = only(filter(row -> row["grid_id"] == 1, subcase["spc_forces"]))
data = JSON.json((values = [tip["t2"], tip["r3"], root["r3"]], stages = result["timings"]))
mark("JSON ready")
println(data)
flush(stdout)
