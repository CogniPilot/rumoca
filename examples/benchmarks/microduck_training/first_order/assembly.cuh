// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
#pragma once

namespace compiled {
constexpr int nq = n + 1;
struct State {
    float q[nq], v[n], warm[n], tau[n], ext[n], battery[2], previous[nu];
};
struct Seed {
    float q[nq], v[n], tau[n], ext[n], battery[2], previous[nu];
};
__device__ inline int parent(int body) { return int(parents[body]) - 1; }
__device__ inline int bodyOf(int dof) { return dof >= 6 ? dof - 5 : 0; }
// The six free coordinates precede parent-first scalar hinges.
__device__ inline int ancestor(int dof) { return dof < 6 ? dof - 1 : parent(bodyOf(dof)) + 5; }
__device__ inline void add(float* y, const float* x, int size) {
    for (int i = 0; i < size; ++i)
        y[i] += x[i];
}

struct Assembly : System {
    struct Link {
        float frame[25], part[16];
    } links[bodies];
    float column[n][6], momentum[n][6], drive[nu][6], motor[nu][3], voltage;
    int limit[nu], contact[spheres];
    float point[spheres][4], weight[spheres];

    __device__ void dynamics(const State& s) {
        ROOT(links[0].frame, s.q, s.v);
        for (int b = 1; b < bodies; ++b) {
            const float joint[] = {s.q[b + 6], s.v[b + 5]};
            LINK(links[b].frame, links[parent(b)].frame, s.q, mounts[b - 1], joint);
        }
        for (int b = bodies - 1; b >= 0; --b) {
            auto& link = links[b];
            PART(link.part, link.frame, s.q, link.frame + 7, inertias[b]);
            for (int c = b + 1; c < bodies; ++c)
                if (parent(c) == b) {
                    float child[16];
                    CHILD(child, links[c].part, link.frame, links[c].frame);
                    add(link.part, child, 16);
                }
            if (b)
                HINGE(rhs + b + 5, link.frame + 16, link.part + 3);
            else
                BASE(rhs, link.frame + 3, link.part);
        }
        for (int i = 0; i < n; ++i) {
            const auto& link = links[bodyOf(i)];
            for (int k = 0; k < 6; ++k)
                column[i][k] = i < 3   ? float(k == 3 + i)
                               : i < 6 ? (k < 3 ? link.frame[16 + 3 * (i - 3) + k] : 0.f)
                                       : link.frame[19 + k];
            MOMENTUM(momentum[i], link.part + 6, column[i]);
            for (int j = 0; j <= i; ++j)
                mass[i][j] = mass[j][i] = 0;
            for (int j = i; j >= 0; j = ancestor(j)) {
                MASS(&mass[i][j], column[j], momentum[i]);
                mass[j][i] = mass[i][j];
            }
            if (i >= 6)
                mass[i][i] += joints[i - 6][2];
        }
    }

    __device__ void actuate(const State& s, const float* ctrl) {
        SUPPLY(&voltage, s.tau + 6, s.battery);
        count = nu;
        for (int j = 0; j < nu; ++j) {
            const int i = j + 6;
            const float x[] = {s.q[i + 1], s.v[i], ctrl[j], s.tau[i], s.ext[i], voltage};
            for (int k = 0; k < 6; ++k)
                drive[j][k] = x[k];
            DRIVE(motor[j], drive[j]);
            rhs[i] += motor[j][0];
            auto& r = row[j];
            for (int k = 0; k < n; ++k)
                r.jac[k] = float(k == i);
            const float input[] = {s.v[i], joints[j][4]};
            FRICTION(r.terms, input);
            r.bound = motor[j][2];
            float edge[2];
            BOUND(edge, s.q + i + 1, joints[j]);
            limit[j] = -1;
            if (edge[0] < 0) {
                limit[j] = count++;
                auto& l = row[limit[j]];
                for (int k = 0; k < n; ++k)
                    l.jac[k] = k == i ? edge[1] : 0.f;
                float speed = edge[1] * s.v[i];
                TERMS(l.terms, edge, &speed, joints[j] + 4);
                l.bound = 0;
            }
        }
    }

    __device__ void floor(const State& s) {
        for (int c = 0; c < spheres; ++c) {
            const float* shape = contacts[c];
            const int body = int(shape[4]) - 1;
            WITNESS(point[c], links[body].frame, shape);
            contact[c] = -1;
            if (point[c][3] >= 0)
                continue;
            contact[c] = count;
            INVERSE(weight + c, shape + 5);
            for (int r = 0; r < 4; ++r)
                for (int i = 0; i < n; ++i)
                    row[count + r].jac[i] = 0;
            for (int i = body + 5; i >= 0; i = ancestor(i)) {
                float edges[4];
                EDGES(edges, column[i], s.q, point[c], shape + 6);
                for (int r = 0; r < 4; ++r)
                    row[count + r].jac[i] = edges[r];
            }
            for (int r = 0; r < 4; ++r) {
                auto& e = row[count++];
                float speed = inner(e.jac, s.v, n);
                TERMS(e.terms, point[c] + 3, &speed, weight + c);
                e.bound = 0;
            }
        }
    }

    __device__ void step(const State& s, const float* ctrl, State& out) {
        if (owner()) {
            dynamics(s);
            actuate(s, ctrl);
            floor(s);
        }
        minimize(s.warm);
        if (failed())
            return;
        if (owner()) {
            float next[nq + n];
            INTEGRATE(next, s.q, s.v, advanced);
            for (int i = 0; i < nq; ++i)
                out.q[i] = next[i];
            for (int i = 0; i < n; ++i) {
                out.v[i] = next[nq + i];
                out.warm[i] = acc[i];
                if (i >= 6) {
                    out.tau[i] = motor[i - 6][1];
                    const float ma = inner(mass[i], acc, n);
                    FEEDBACK(out.ext + i, &ma, motor[i - 6], row[i - 6].response + 1);
                } else
                    out.tau[i] = out.ext[i] = 0;
            }
            for (int i = 0; i < 2; ++i)
                out.battery[i] = s.battery[i];
            for (int j = 0; j < nu; ++j)
                out.previous[j] = s.previous[j];
        }
        join();
    }
};
} // namespace compiled
