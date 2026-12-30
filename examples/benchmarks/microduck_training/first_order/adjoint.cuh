// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Implicit adjoint on the accepted active set. See the Modelica inertiaLoad
// and feedback owners for the second use of the accepted momentum.
#pragma once

namespace compiled {
struct Adjoint : Assembly {
    Link bars[bodies];
    float columns[n][6];
    Vector lambda, y;
    Seed load;

    __device__ void multipliers(const State& s, const Seed& seed) {
        if (owner()) {
            load = {};
            float zbar[nq + n], input[nq + n * 2];
            for (int i = 0; i < nq; ++i)
                zbar[i] = seed.q[i];
            for (int i = 0; i < n; ++i)
                zbar[nq + i] = seed.v[i];
            INTEGRATE_bar(zbar, input, s.q, s.v, advanced);
            add(load.q, input, nq);
            add(load.v, input + nq, n);
            for (int i = 0; i < n; ++i)
                y[i] = input[nq + n + i];
        }
        solve(Form::Damped, y);
        if (failed())
            return;
        if (owner()) {
            Vector rhsDual;
            for (int i = 0; i < n; ++i)
                rhsDual[i] = y[i] + (i >= 6 ? seed.ext[i] : 0.f);
            for (int i = 0; i < n; ++i) {
                lambda[i] = inner(mass[i], rhsDual, n);
                if (i >= 6)
                    lambda[i] += row[i - 6].response[2] * seed.ext[i];
                for (int j = 0; j < 6; ++j)
                    columns[i][j] = 0;
            }
        }
        solve(Form::Hessian, lambda);
        if (owner())
            for (auto& b : bars)
                b = {};
    }

    __device__ void driveBack(const State& s, const Seed& seed, float* ctrl) {
        float scale = 0;
        for (int j = 0; j < nu; ++j) {
            const int i = j + 6;
            const auto& r = row[j];
            const float force = lambda[i] - seed.ext[i];
            const float rowSeed[] = {0, force, 0, 0};
            float bar[3];
            ROW_bar(rowSeed, bar, r.input);
            const float motorSeed[] = {force, seed.tau[i], bar[2]};
            float motorBar[6];
            DRIVE_bar(motorSeed, motorBar, drive[j]);
            const float termsSeed[] = {-bar[1], bar[0]}, speed[] = {s.v[i], joints[j][4]};
            float termsBar[2];
            FRICTION_bar(termsSeed, termsBar, speed);
            load.q[i + 1] += motorBar[0];
            load.v[i] += motorBar[1] + termsBar[0];
            ctrl[j] += motorBar[2];
            load.tau[i] += motorBar[3];
            load.ext[i] += motorBar[4];
            scale += motorBar[5];
        }
        float supplyBar[nu + 2];
        SUPPLY_bar(&scale, supplyBar, s.tau + 6, s.battery);
        add(load.tau + 6, supplyBar, nu);
        add(load.battery, supplyBar + nu, 2);
        add(load.battery, seed.battery, 2);
    }

    // Geometry changes the applied normal, the acceleration residual and
    // the reference speed. Differentiate all three uses of each column.
    __device__ float rowBack(const State& s, const Row& r, float gap, float iw, Vector& jet) {
        const float seed[] = {0, inner(r.jac, lambda, n), 0, 0};
        float bar[3];
        ROW_bar(seed, bar, r.input);
        const float refSeed[] = {-bar[1], bar[0]}, speed = inner(r.jac, s.v, n);
        float termsBar[3];
        TERMS_bar(refSeed, termsBar, &gap, &speed, &iw);
        for (int i = 0; i < n; ++i) {
            jet[i] = lambda[i] * r.response[1] + bar[1] * acc[i] + termsBar[1] * s.v[i];
            load.v[i] += termsBar[1] * r.jac[i];
        }
        return termsBar[0];
    }

    __device__ void contactsBack(const State& s) {
        for (int j = 0; j < nu; ++j)
            if (limit[j] >= 0) {
                float bound[2], bar[3];
                Vector jet;
                BOUND(bound, s.q + 7 + j, joints[j]);
                const float seed[] = {rowBack(s, row[limit[j]], bound[0], joints[j][4], jet),
                                      jet[6 + j]};
                BOUND_bar(seed, bar, s.q + 7 + j, joints[j]);
                load.q[j + 7] += bar[0];
            }
        for (int c = 0; c < spheres; ++c)
            if (contact[c] >= 0) {
                const auto* shape = contacts[c];
                const int b = int(shape[4]) - 1;
                Vector jet[4];
                float pointBar[4] = {};
                for (int face = 0; face < 4; ++face)
                    pointBar[3] +=
                        rowBack(s, row[contact[c] + face], point[c][3], weight[c], jet[face]);
                for (int i = b + 5; i >= 0; i = ancestor(i)) {
                    const float seed[] = {jet[0][i], jet[1][i], jet[2][i], jet[3][i]};
                    float bar[13];
                    EDGES_bar(seed, bar, column[i], s.q, point[c], shape + 6);
                    add(columns[i], bar, 6);
                    add(load.q, bar + 6, 3);
                    add(pointBar, bar + 9, 3);
                }
                float bar[11];
                WITNESS_bar(pointBar, bar, links[b].frame, shape);
                add(bars[b].frame, bar, 7);
            }
    }

    __device__ void inertiaBack(const Seed& seed) {
        for (int i = 0; i < n; ++i) {
            const int b = bodyOf(i);
            float momentumBar[6] = {};
            const float left[] = {acc[i], y[i], advanced[i], lambda[i], i >= 6 ? seed.ext[i] : 0.f};
            for (int j = i; j >= 0; j = ancestor(j)) {
                const float right[] = {acc[j], y[j], advanced[j], lambda[j],
                                       j >= 6 ? seed.ext[j] : 0.f};
                float pair[2];
                INERTIALOAD(pair, left, right);
                const float weight = i == j ? pair[0] : pair[0] + pair[1];
                for (int k = 0; k < 6; ++k) {
                    columns[j][k] += weight * momentum[i][k];
                    momentumBar[k] += weight * column[j][k];
                }
            }
            float bar[16];
            MOMENTUM_bar(momentumBar, bar, links[b].part + 6, column[i]);
            add(bars[b].part + 6, bar, 10);
            add(columns[i], bar + 10, 6);
        }
        for (int i = 6; i < n; ++i)
            add(bars[bodyOf(i)].frame + 19, columns[i], 6);
        for (int i = 3; i < 6; ++i)
            add(bars[0].frame + 16 + 3 * (i - 3), columns[i], 3);
    }

    __device__ void biasBack(const State& s) {
        for (int b = 0; b < bodies; ++b) {
            const auto& link = links[b];
            auto& bar = bars[b];
            if (b) {
                const int p = parent(b);
                float grad[22];
                CHILD_bar(bars[p].part, grad, link.part, links[p].frame, link.frame);
                add(bar.part, grad, 16);
                add(bars[p].frame, grad + 16, 3);
                add(bar.frame, grad + 19, 3);
                float driveBar[6];
                HINGE_bar(lambda + b + 5, driveBar, link.frame + 16, link.part + 3);
                add(bar.frame + 16, driveBar, 3);
                add(bar.part + 3, driveBar + 3, 3);
            } else {
                float grad[10];
                BASE_bar(lambda, grad, link.frame + 3, link.part);
                add(bar.frame + 3, grad, 4);
                add(bar.part, grad + 4, 6);
            }
            float grad[30];
            PART_bar(bar.part, grad, link.frame, s.q, link.frame + 7, inertias[b]);
            add(bar.frame, grad, 7);
            add(load.q, grad + 7, 3);
            add(bar.frame + 7, grad + 10, 9);
        }
        for (int b = bodies - 1; b > 0; --b) {
            const int p = parent(b);
            const float joint[] = {s.q[b + 6], s.v[b + 5]};
            float grad[31];
            LINK_bar(bars[b].frame, grad, links[p].frame, s.q, mounts[b - 1], joint);
            add(bars[p].frame, grad, 16);
            add(load.q, grad + 16, 3);
            load.q[b + 6] += grad[29];
            load.v[b + 5] += grad[30];
        }
        float bar[13];
        ROOT_bar(bars[0].frame, bar, s.q, s.v);
        add(load.q, bar, 7);
        add(load.v, bar + 7, 6);
    }

    __device__ void reverse(const State& s, const Seed& seed, float* ctrl) {
        multipliers(s, seed);
        if (failed())
            return;
        if (owner()) {
            driveBack(s, seed, ctrl);
            contactsBack(s);
            inertiaBack(seed);
            biasBack(s);
        }
        join();
    }
};
} // namespace compiled
