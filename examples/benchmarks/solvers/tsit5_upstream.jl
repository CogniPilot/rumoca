# SPDX-License-Identifier: Apache-2.0
using OrdinaryDiffEqTsit5: Tsit5
using Printf: @printf
using SciMLBase: ODEProblem, solve, successful_retcode

const CHECKPOINTS = [0.001, 0.01, 0.1, 1.0, 5.0, 10.0]

function stiff_rhs!(dx, x, _, t)
    dx[1] = -1000 * (x[1] - cos(t)) - sin(t)
    dx[2] = -x[2] + x[1] - cos(t)
    return nothing
end

function oscillator_rhs!(dx, x, _, t)
    dx[1] = x[2]
    dx[2] = -x[1]
    return nothing
end

function integrate(problem, tolerance)
    solution = solve(problem, Tsit5(); dt=0.01, reltol=tolerance, abstol=tolerance,
                     tstops=CHECKPOINTS, saveat=CHECKPOINTS, save_start=false,
                     save_everystep=false, dense=false, maxiters=2_000_000)
    successful_retcode(solution) || error("Tsit5 failed with $(solution.retcode)")
    solution.t == CHECKPOINTS || error("unexpected Tsit5 checkpoints")
    return solution
end

function exact_error(solution, stiff)
    maximum(zip(solution.t, solution.u)) do (t, state)
        x1 = cos(t) + (stiff ? 0.1 * exp(-1000 * t) : 0.0)
        x2 = stiff ? exp(-t) * (1 - 0.1 / 999 * expm1(-999 * t)) : -sin(t)
        max(abs(state[1] - x1), abs(state[2] - x2))
    end
end

function main(args)
    length(args) == 3 || error("usage: tsit5_upstream.jl PROBLEM TOLERANCE REPEATS")
    name, requested_tolerance, requested_repeats = args
    name in ("stiff", "oscillator") || error("unknown problem $(name)")
    tolerance = parse(Float64, requested_tolerance)
    repeats = parse(Int, requested_repeats)
    isfinite(tolerance) && tolerance > 0 && repeats > 0 ||
        error("tolerance and repeats must be positive and finite")

    stiff = name == "stiff"
    rhs = stiff ? stiff_rhs! : oscillator_rhs!
    initial = stiff ? [1.1, 1.0] : [1.0, 0.0]
    problem = ODEProblem(rhs, initial, (0.0, last(CHECKPOINTS)))
    solution = integrate(problem, tolerance)
    error_at_checkpoints = exact_error(solution, stiff)
    isfinite(error_at_checkpoints) || error("nonfinite Tsit5 checkpoint error")
    times = map(1:5) do _
        @elapsed for _ in 1:repeats
            integrate(problem, tolerance)
        end
    end

    x1, x2 = solution.u[end]
    @printf("{\"problem\":\"%s\",\"rtol\":%.17g,\"repeats\":%d,", name, tolerance, repeats)
    @printf("\"x\":[%.17g,%.17g],\"steps\":%d,\"rejected_steps\":%d,",
            x1, x2, solution.stats.naccept, solution.stats.nreject)
    @printf("\"max_error\":%.17g,\"best_seconds\":%.17g,\"worst_seconds\":%.17g}\n",
            error_at_checkpoints, minimum(times), maximum(times))
end

main(ARGS)
