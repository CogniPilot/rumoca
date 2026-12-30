// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Implicit adjoint on the accepted active set. See the Modelica inertiaLoad
// and feedback owners for the second use of the accepted momentum.
#pragma once

namespace compiled {
struct Adjoint : Assembly {

    __device__ void multipliers(const State& s, const Seed& seed, Factors* ledger) {
        if (owner()) {
            ::new (&pull) Reverse;
            pull.load = {};
            float zbar[nq + n], input[nq + n * 2];
            for (int i = 0; i < nq; ++i)
                zbar[i] = seed.q[i];
            for (int i = 0; i < n; ++i)
                zbar[nq + i] = seed.v[i];
            INTEGRATE_bar(zbar, input, s.q, s.v, advanced);
            add(pull.load.q, input, nq);
            add(pull.load.v, input + nq, n);
            for (int i = 0; i < n; ++i)
                pull.y[i] = input[nq + n + i];
        }
        solve(Form::Damped, pull.y, ledger ? &ledger->damped : nullptr, ledger != nullptr);
        if (failed())
            return;
        // Neither Newton scratch vector is live in the implicit adjoint.
        auto& rhsDual = direction;
        for (int i = rank(); i < n; i += workers)
            rhsDual[i] = pull.y[i] + (i >= 6 ? seed.ext[i] : 0.f);
        join();
        for (int i = rank(); i < n; i += workers) {
            pull.lambda[i] = inner(mass[i], rhsDual, n);
            if (i >= 6)
                pull.lambda[i] += row[i - 6].response[2] * seed.ext[i];
            for (int j = 0; j < 6; ++j)
                pull.columns[i][j] = 0;
        }
        solve(Form::Hessian, pull.lambda,
              ledger && ledger->accepted ? &ledger->hessian : nullptr, true);
    }

    __device__ void driveBack(const State& s, const Seed& seed, float* ctrl) {
        Operations local;
        auto& voltageLoad = rhs;
        for (int j = rank(); j < nu; j += workers) {
            const int i = j + 6;
            const auto& r = row[j];
            const float force = pull.lambda[i] - seed.ext[i];
            const float rowSeed[] = {0, force, 0, 0};
            float bar[3];
            r.pull(local, rowSeed, bar);
            const float motorSeed[] = {force, seed.tau[i], bar[2]};
            float motorBar[6];
            local.DRIVE_bar(motorSeed, motorBar, drive[j]);
            const float termsSeed[] = {-bar[1], bar[0]}, speed[] = {s.v[i], joints[j][4]};
            float termsBar[2];
            local.FRICTION_bar(termsSeed, termsBar, speed);
            pull.load.q[i + 1] += motorBar[0];
            pull.load.v[i] += motorBar[1] + termsBar[0];
            ctrl[j] += motorBar[2];
            pull.load.tau[i] += motorBar[3];
            pull.load.ext[i] += motorBar[4];
            voltageLoad[j] = motorBar[5];
        }
        capture(local);
        join();
        if (!owner())
            return;
        float scale = 0;
        for (int j = 0; j < nu; ++j)
            scale += voltageLoad[j];
        float supplyBar[nu + 2];
        SUPPLY_bar(&scale, supplyBar, s.tau + 6, s.battery);
        add(pull.load.tau + 6, supplyBar, nu);
        add(pull.load.battery, supplyBar + nu, 2);
        add(pull.load.battery, seed.battery, 2);
    }

    // The accepted Hessian solve and motor pullback have finished. Store
    // the three independent loads in the now-dead terms of each active row.
    __device__ void rowBack(Operations& op, const State& s, int index, float gap, float iw) {
        auto& r = row[index];
        const float seed[] = {0, product(index, pull.lambda), 0, 0};
        float bar[3];
        r.pull(op, seed, bar);
        const float refSeed[] = {-bar[1], bar[0]}, speed = product(index, s.v);
        float termsBar[3];
        op.TERMS_bar(refSeed, termsBar, &gap, &speed, &iw);
        r.response[2] = bar[1];
        r.terms[0] = termsBar[0];
        r.terms[1] = termsBar[1];
    }

    // Geometry changes the applied normal, acceleration residual and reference speed.
    __device__ float jet(const State& s, const Row& r, int i) const {
        return pull.lambda[i] * r.response[1] + r.response[2] * acc[i] + r.terms[1] * s.v[i];
    }

    __device__ void constraintLoads(Operations& op, const State& s) {
        for (int j = rank(); j < nu; j += workers) {
            if (limit[j] < 0)
                continue;
            float bound[2], bar[3];
            op.BOUND(bound, s.q + 7 + j, joints[j]);
            Row& r = row[limit[j]];
            rowBack(op, s, limit[j], bound[0], joints[j][4]);
            const float seed[] = {r.terms[0], jet(s, r, 6 + j)};
            op.BOUND_bar(seed, bar, s.q + 7 + j, joints[j]);
            pull.load.q[j + 7] += bar[0];
        }
        for (int face = rank(); face < 4 * spheres; face += workers) {
            int c = face / 4;
            if (contact[c] >= 0)
                rowBack(op, s, contact[c] + face % 4, point[c][3], weight[c]);
        }
        join();
        // Joint limits precede floor contacts. Within a coordinate the sum
        // still visits every row in the same order as the serial pullback.
        for (int i = rank(); i < n; i += workers)
            for (int r = nu; r < count; ++r)
                pull.load.v[i] += row[r].terms[1] * jac(r, i);
    }

    __device__ void contactsBack(const State& s) {
        Operations op;
        join();
        constraintLoads(op, s);
        join();
        if (owner())
            ::new (&loads) LinkLoads;
        join();
        for (int b = rank(); b < bodies; b += workers)
            loads.bars[b] = {};
        join();
        // The matrix is no longer live. Its first six columns hold one
        // partial load per ancestor until the ordered chain fold below.
        auto& partial = mass;
        for (int c = 0; c < spheres; ++c) {
            if (contact[c] < 0)
                continue;
            const auto* shape = contacts[c];
            const int b = int(shape[4]) - 1;
            const Row* first = row + contact[c];
            for (int depth = rank(); depth < n; depth += workers) {
                int i = b + 5;
                for (int k = 0; k < depth && i >= 0; ++k)
                    i = ancestor(i);
                if (i < 0)
                    break;
                float seed[4], bar[13];
                for (int face = 0; face < 4; ++face)
                    seed[face] = jet(s, first[face], i);
                op.EDGES_bar(seed, bar, column[i], s.q, point[c], shape + 6);
                add(pull.columns[i], bar, 6);
                for (int k = 0; k < 6; ++k)
                    partial[i][k] = bar[6 + k];
            }
            join();
            if (owner()) {
                float pointBar[4] = {};
                for (int face = 0; face < 4; ++face)
                    pointBar[3] += first[face].terms[0];
                for (int i = b + 5; i >= 0; i = ancestor(i)) {
                    add(pull.load.q, partial[i], 3);
                    add(pointBar, partial[i] + 3, 3);
                }
                float bar[11];
                op.WITNESS_bar(pointBar, bar, links[b].frame, shape);
                add(loads.bars[b].frame, bar, 7);
            }
            join();
        }
        capture(op);
        join();
    }

    __device__ void inertiaBack(const Seed& seed) {
        // Both solves have finished. Reuse the mass matrix for pair weights
        // (lower triangle) and their structural support (upper triangle).
        auto& pairLoad = mass;
        Operations local;
        for (int i = rank(); i < n; i += workers) {
            for (int j = 0; j < i; ++j)
                pairLoad[j][i] = 0;
            const int b = bodyOf(i);
            float momentumBar[6] = {};
            const float left[] = {
                acc[i], pull.y[i], advanced[i], pull.lambda[i], i >= 6 ? seed.ext[i] : 0.f};
            for (int j = i; j >= 0; j = ancestor(j)) {
                const float right[] = {acc[j], pull.y[j], advanced[j], pull.lambda[j],
                                       j >= 6 ? seed.ext[j] : 0.f};
                float pair[2];
                local.INERTIALOAD(pair, left, right);
                const float weight = i == j ? pair[0] : pair[0] + pair[1];
                if (i == j) {
                    for (int k = 0; k < 6; ++k)
                        pull.columns[i][k] += weight * momentum[i][k];
                } else {
                    pairLoad[i][j] = weight;
                    pairLoad[j][i] = 1;
                }
                for (int k = 0; k < 6; ++k)
                    momentumBar[k] += weight * column[j][k];
            }
            float bar[16];
            local.MOMENTUM_bar(momentumBar, bar, links[b].part + 6, column[i]);
            if (i < 6) {
                for (int k = 0; k < 10; ++k)
                    pull.basePart[i][k] = bar[k];
            } else
                add(loads.bars[b].part + 6, bar, 10);
            add(pull.columns[i], bar + 10, 6);
        }
        capture(local);
        join();
        if (owner())
            for (int i = 0; i < 6; ++i)
                add(loads.bars[0].part + 6, pull.basePart[i], 10);

        // A column receives its own diagonal and momentum loads first,
        // then the off-diagonal terms in ascending descendant order.
        for (int j = rank(); j < n; j += workers) {
            for (int i = j + 1; i < n; ++i) {
                if (!pairLoad[j][i])
                    continue;
                for (int k = 0; k < 6; ++k)
                    pull.columns[j][k] += pairLoad[i][j] * momentum[i][k];
            }
            if (j >= 6)
                add(loads.bars[bodyOf(j)].frame + 19, pull.columns[j], 6);
            else if (j >= 3)
                add(loads.bars[0].frame + 16 + 3 * (j - 3), pull.columns[j], 3);
        }
        join();
    }

    __device__ void distributeBias(Operations& op) {
        sweep(false, [&](int b) {
            const auto& link = links[b];
            auto& bar = loads.bars[b];
            if (b) {
                const int p = parent(b);
                float grad[22];
                op.CHILD_bar(loads.bars[p].part, grad, link.part, links[p].frame, link.frame);
                add(bar.part, grad, 16);
                // Retain the parent contribution until after its own PART pullback.
                for (int j = 0; j < 3; ++j)
                    column[b][j] = grad[16 + j];
                add(bar.frame, grad + 19, 3);
                float driveBar[6];
                op.HINGE_bar(pull.lambda + b + 5, driveBar, link.frame + 16, link.part + 3);
                add(bar.frame + 16, driveBar, 3);
                add(bar.part + 3, driveBar + 3, 3);
            } else {
                float grad[10];
                op.BASE_bar(pull.lambda, grad, link.frame + 3, link.part);
                add(bar.frame + 3, grad, 4);
                add(bar.part, grad + 4, 6);
            }
        });
    }

    __device__ void biasBack(const State& s) {
        Operations local;
        distributeBias(local);
        // The primal columns and momenta are no longer live. Gather the
        // cross-link contributions in their original parent-first order.
        for (int b = rank(); b < bodies; b += workers) {
            const auto& link = links[b];
            auto& bar = loads.bars[b];
            float grad[30];
            local.PART_bar(bar.part, grad, link.frame, s.q, link.frame + 7, inertias[b]);
            add(bar.frame, grad, 7);
            for (int j = 0; j < 3; ++j)
                momentum[b][j] = grad[7 + j];
            add(bar.frame + 7, grad + 10, 9);
        }
        join();
        if (owner())
            for (int b = 0; b < bodies; ++b) {
                if (b)
                    add(loads.bars[parent(b)].frame, column[b], 3);
                add(pull.load.q, momentum[b], 3);
            }
        join();
        // Siblings never write to their parent. Stage the child load in
        // its dead PART slot and combine in the original descending order.
        sweep(true, [&](int b) {
            for (int c = bodies - 1; c > b; --c)
                if (parent(c) == b)
                    add(loads.bars[b].frame, loads.bars[c].part, 16);
            if (!b)
                return;
            const int p = parent(b);
            const float joint[] = {s.q[b + 6], s.v[b + 5]};
            float grad[31];
            local.LINK_bar(loads.bars[b].frame, grad, links[p].frame, s.q, mounts[b - 1], joint);
            for (int j = 0; j < 16; ++j)
                loads.bars[b].part[j] = grad[j];
            for (int j = 0; j < 3; ++j)
                column[b][j] = grad[16 + j];
            pull.load.q[b + 6] += grad[29];
            pull.load.v[b + 5] += grad[30];
        });
        capture(local);
        join();
        if (!owner())
            return;
        for (int b = bodies - 1; b > 0; --b)
            add(pull.load.q, column[b], 3);
        float bar[13];
        ROOT_bar(loads.bars[0].frame, bar, s.q, s.v);
        add(pull.load.q, bar, 7);
        add(pull.load.v, bar + 7, 6);
    }

    __device__ void reverse(const State& s, const Seed& seed, float* ctrl, Factors* ledger) {
        multipliers(s, seed, ledger);
        if (failed())
            return;
        driveBack(s, seed, ctrl);
        contactsBack(s);
        inertiaBack(seed);
        biasBack(s);
        join();
    }
};
} // namespace compiled
