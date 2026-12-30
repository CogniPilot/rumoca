// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
#pragma once

namespace compiled {
struct State {
    float q[nq], v[n], warm[n], tau[n], ext[n], battery[2], previous[nu];
};
__device__ inline int parent(int body) { return int(parents[body]) - 1; }
__device__ inline int bodyOf(int dof) { return dof >= 6 ? dof - 5 : 0; }
// The six free coordinates precede parent-first scalar hinges.
__device__ inline int ancestor(int dof) { return dof < 6 ? dof - 1 : parent(bodyOf(dof)) + 5; }
__device__ inline void add(float* y, const float* x, int size) {
    for (int i = 0; i < size; ++i)
        y[i] += x[i];
}

// Bodies are topologically numbered. On a one-warp tree, assign each
// body a lane. The barriers separate parent and child levels only.
template <class F> __device__ inline void sweep(bool inward, F apply) {
#ifdef __CUDACC__
    if constexpr (bodies <= workers) {
        const int b = rank();
        int depth = b < bodies ? 0 : -1;
        if (b < bodies)
            for (int p = b; p > 0; p = parent(p))
                ++depth;
        int levels = depth;
        for (int shift = workers / 2; shift; shift >>= 1)
            levels = max(levels, __shfl_xor_sync(0xffffffff, levels, shift));
        for (int t = 0; t <= levels; ++t) {
            if (depth == (inward ? levels - t : t))
                apply(b);
            join();
        }
        return;
    }
#endif
    if (owner())
        for (int i = 0; i < bodies; ++i)
            apply(inward ? bodies - 1 - i : i);
    join();
}

struct Assembly : System {
    Link links[bodies];
    float column[n][6], momentum[n][6], drive[nu][6], motor[nu][3], voltage;
    int limit[nu], contact[spheres];
    float point[spheres][4], weight[spheres];

    __device__ void kinematics(Operations& op, const State& s) {
        sweep(false, [&](int b) {
            if (!b) {
                op.ROOT(links[0].frame, s.q, s.v);
                return;
            }
            const float joint[] = {s.q[b + 6], s.v[b + 5]};
            op.LINK(links[b].frame, links[parent(b)].frame, s.q, mounts[b - 1], joint);
        });
    }

    __device__ void foldChildren(Operations& op) {
        sweep(true, [&](int b) {
            auto& link = links[b];
            for (int c = b + 1; c < bodies; ++c)
                if (parent(c) == b) {
                    float child[16];
                    op.CHILD(child, links[c].part, link.frame, links[c].frame);
                    add(link.part, child, 16);
                }
            if (b)
                op.HINGE(rhs + b + 5, link.frame + 16, link.part + 3);
            else
                op.BASE(rhs, link.frame + 3, link.part);
        });
    }

    // Each lane builds a column and its momentum. The second sweep reads
    // all ancestor columns and owns both entries of each symmetric pair.
    __device__ void massMatrix(Operations& op) {
        for (int i = rank(); i < n; i += workers) {
            const auto& link = links[bodyOf(i)];
            for (int k = 0; k < 6; ++k)
                column[i][k] = i < 3   ? float(k == 3 + i)
                               : i < 6 ? (k < 3 ? link.frame[16 + 3 * (i - 3) + k] : 0.f)
                                       : link.frame[19 + k];
            op.MOMENTUM(momentum[i], link.part + 6, column[i]);
        }
        join();
        for (int i = rank(); i < n; i += workers) {
            for (int j = 0; j <= i; ++j)
                mass[i][j] = mass[j][i] = 0;
            for (int j = i; j >= 0; j = ancestor(j)) {
                op.MASS(&mass[i][j], column[j], momentum[i]);
                mass[j][i] = mass[i][j];
            }
            if (i >= 6)
                mass[i][i] += joints[i - 6][2];
        }
    }

    __device__ void actuate(Operations& op, const State& s, const float* ctrl) {
        for (int j = rank(); j < nu; j += workers) {
            const int i = j + 6;
            const float x[] = {s.q[i + 1], s.v[i], ctrl[j], s.tau[i], s.ext[i], voltage};
            for (int k = 0; k < 6; ++k)
                drive[j][k] = x[k];
            op.DRIVE(motor[j], drive[j]);
            rhs[i] += motor[j][0];
            auto& r = row[j];
            const float input[] = {s.v[i], joints[j][4]};
            op.FRICTION(r.terms, input);
            r.bound = motor[j][2];
        }
    }

    // Keep the exact constraint order, including simultaneous joint limits
    // and touches. Only the owner assigns offsets into the contact rows.
    __device__ void assignRows(const State& s) {
        count = nu;
        for (int j = 0; j < nu; ++j) {
            const int i = j + 6;
            float edge[2];
            BOUND(edge, s.q + i + 1, joints[j]);
            limit[j] = -1;
            if (edge[0] < 0) {
                limit[j] = count++;
                auto& l = row[limit[j]];
                limitAxis[limit[j] - nu] = {i, edge[1]};
                float speed = edge[1] * s.v[i];
                TERMS(l.terms, edge, &speed, joints[j] + 4);
                l.bound = 0;
            }
        }
        floorBase = count;
        for (int c = 0; c < spheres; ++c) {
            contact[c] = -1;
            if (point[c][3] >= 0)
                continue;
            contact[c] = count;
            count += 4;
        }
    }

    __device__ void floor(Operations& op, const State& s) {
        for (int c = rank(); c < spheres; c += workers) {
            const int start = contact[c];
            if (start < 0)
                continue;
            const float* shape = contacts[c];
            const int body = int(shape[4]) - 1;
            op.INVERSE(weight + c, shape + 5);
            for (int r = 0; r < 4; ++r)
                for (int i = 0; i < n; ++i)
                    plane.faces[start + r - floorBase][i] = 0;
            for (int i = body + 5; i >= 0; i = ancestor(i)) {
                float edges[4];
                op.EDGES(edges, column[i], s.q, point[c], shape + 6);
                for (int r = 0; r < 4; ++r)
                    plane.faces[start + r - floorBase][i] = edges[r];
            }
            for (int r = 0; r < 4; ++r) {
                auto& e = row[start + r];
                float speed = inner(plane.faces[start + r - floorBase], s.v, n);
                op.TERMS(e.terms, point[c] + 3, &speed, weight + c);
                e.bound = 0;
            }
        }
    }

    __device__ void assemble(const State& s, const float* ctrl) {
        Operations local;
        if (owner())
            ::new (&plane) Plane;
        kinematics(local, s);
        if (owner())
            local.SUPPLY(&voltage, s.tau + 6, s.battery);
        for (int b = rank(); b < bodies; b += workers) {
            auto& link = links[b];
            local.PART(link.part, link.frame, s.q, link.frame + 7, inertias[b]);
        }
        for (int c = rank(); c < spheres; c += workers) {
            const float* shape = contacts[c];
            const int body = int(shape[4]) - 1;
            local.WITNESS(point[c], links[body].frame, shape);
        }
        join();
        foldChildren(local);
        if (owner())
            assignRows(s);
        join();
        massMatrix(local);
        actuate(local, s, ctrl);
        floor(local, s);
        capture(local);
        join();
    }

    __device__ void step(const State& s, const float* ctrl, State& out, Factors* ledger = nullptr) {
        assemble(s, ctrl);
        minimize(s.warm, ledger);
        if (failed())
            return;
        if (owner()) {
            float next[nq + n];
            INTEGRATE(next, s.q, s.v, advanced);
            for (int i = 0; i < nq; ++i)
                out.q[i] = next[i];
            for (int i = 0; i < n; ++i)
                out.v[i] = next[nq + i];
            for (int i = 0; i < 2; ++i)
                out.battery[i] = s.battery[i];
            for (int j = 0; j < nu; ++j)
                out.previous[j] = s.previous[j];
        }
        join();
        Operations local;
        for (int i = rank(); i < n; i += workers) {
            out.warm[i] = acc[i];
            if (i >= 6) {
                out.tau[i] = motor[i - 6][1];
                const float ma = search.bias[i];
                local.FEEDBACK(out.ext + i, &ma, motor[i - 6], row[i - 6].response + 1);
            } else
                out.tau[i] = out.ext[i] = 0;
        }
        capture(local);
        join();
    }
};
} // namespace compiled
