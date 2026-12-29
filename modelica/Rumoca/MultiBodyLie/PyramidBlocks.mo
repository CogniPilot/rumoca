// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/step.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
within Rumoca.MultiBodyLie;
package PyramidBlocks "Compact joint limits and friction pyramids on a floating hinge tree"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import crossProduct = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;

  function impedancePower "Use the direct product on quadratic impedance branches"
    input Real x, power;
    output Real y;
  algorithm
    y := if power == 1 then x else if power == 2 then x*x else x^power;
  end impedancePower;

  function coefficients "Positive time-constant parametrization with step-size safety"
    input Real solref[2], solimp[5], gap, step, inverseWeight;
    output Real stiffness, damping, weight;
  algorithm
    assert(solref[1] > 0 and solref[2] > 0 and step > 0, "Expected positive time parameters");
    (stiffness,damping,weight) := positiveCoefficients(solref,solimp,gap,step,inverseWeight);
  end coefficients;

  function rawImpedance "Piecewise positive-power interpolation before rounding guards"
    input Real x, power, mid, low, high;
    output Real raw;
  protected
    Real t, lower, upper, blend;
  algorithm
    t := min(x,1.0);
    lower := impedancePower(t,power)/impedancePower(mid,power-1);
    upper := 1-impedancePower(1-t,power)/impedancePower(1-mid,power-1);
    blend := if power == 1 then t else if t <= mid then lower else upper;
    raw := fma(blend,high-low,low);
  end rawImpedance;

  function blendImpedance "Piecewise positive-power interpolation of the two plateaus"
    input Real x, power, mid, low, high;
    output Real impedance;
  protected
    Real raw;
  algorithm
    raw := rawImpedance(x,power,mid,low,high);
    // Float rounding can put an interior value exactly on either plateau.
    // Preserve its derivative unless the guard actually clips the blend.
    impedance := if x >= 1 or raw > high then high else if raw < low then low else raw;
  end blendImpedance;

  function impedanceBase "Unscaled stiffness, damping and interpolation at the gap"
    input Real solref[2], solimp[5], gap, step;
    output Real k, damping, impedance;
  protected
    Real tc, ratio, low, high, mid, x, power;
  algorithm
    tc := max(solref[1],2*step);
    ratio := solref[2];
    low := min(max(solimp[1],1e-4),0.9999);
    high := min(max(solimp[2],1e-4),0.9999);
    mid := min(max(solimp[4],1e-4),0.9999);
    power := max(solimp[5],1);
    x := abs(gap)/max(solimp[3],1e-15);
    if low == high or solimp[3] <= 1e-15 then
      impedance := (low+high)*0.5;
    else
      impedance := blendImpedance(x,power,mid,low,high);
    end if;
    k := 1/max(1e-15,high*high*tc*tc*ratio*ratio);
    damping := 2/max(1e-15,high*tc);
  end impedanceBase;

  function positiveCoefficients "Smooth branches for the checked time and impedance parameters"
    input Real solref[2], solimp[5], gap, step, inverseWeight;
    output Real stiffness, damping, weight;
  protected
    Real k, impedance;
  algorithm
    (k,damping,impedance) := impedanceBase(solref,solimp,gap,step);
    stiffness := impedance*k;
    weight := 1/max(1e-15,inverseWeight*(1-impedance)/impedance);
  end positiveCoefficients;

  function contact "The common ancestor chain cancels from the relative point velocity"
    input Integer parent[:], pair[2];
    input Real position[:,3], rotation[:,3], axis[size(parent,1)-1,3]
      "Origins for all bodies. Stack each independent root's 3 by 3 frame in rotation";
    input Real point[3], frame[3,3];
    input Integer width = size(parent,1)+5+6*(size(position,1)-size(parent,1));
    output Real J[3,width];
    output Integer column[width];
  protected
    Integer signs[size(position,1)], link, used, body, localAxis, load;
    Real angular[3], linear[3], velocity[3], offset[3];
  algorithm
    assert(size(position,1) >= size(parent,1) and size(rotation,1) == 3*(1+size(position,1)-size(parent,1)),
      "Expected one rotation per independent root");
    signs := fill(0,size(position,1));
    for side in 1:2 loop
      link := pair[side];
      assert(0 <= link and link <= size(signs,1), "Contact body outside the forest");
      if link > size(parent,1) then
        signs[link] := signs[link]+(if side == 1 then -1 else 1);
        link := 0;
      end if;
      for ancestor in 1:size(parent,1) loop
        if link == 0 then
          break;
        end if;
        signs[link] := signs[link]+(if side == 1 then -1 else 1);
        link := parent[link];
      end for;
      assert(link == 0, "The contact tree contains a cycle");
    end for;
    J := zeros(3,size(column,1));
    column := fill(0,size(column,1));
    used := 0;
    offset := point-position[1,:];
    for i in 1:size(parent,1)+5+6*(size(position,1)-size(parent,1)) loop
      load := div(i-size(parent,1),6);
      body := if load > 0 then size(parent,1)+load else max(1,i-5);
      if signs[body] <> 0 then
        if load > 0 then
          localAxis := i-(size(parent,1)+5+6*(load-1));
          if localAxis <= 3 then
            velocity := {if localAxis == j then 1.0 else 0.0 for j in 1:3};
          else
            angular := rotation[3*load+1:3*load+3,localAxis-3];
            velocity := crossProduct(angular,point-position[body,:]);
          end if;
        elseif i <= 3 then
          velocity := {if i == j then 1.0 else 0.0 for j in 1:3};
        elseif i <= 6 then
          velocity := crossProduct(rotation[1:3,i-3],offset);
        else
          angular := axis[i-6,:];
          linear := crossProduct(angular,position[1,:]-position[body,:]);
          velocity := linear+crossProduct(angular,offset);
        end if;
        assert(used < width, "Contact support exceeds the allocated width");
        used := used+1;
        column[used] := i;
        for d in 1:3 loop
          J[d,used] := dot3(frame[d,:],signs[body]*velocity);
        end for;
      end if;
    end for;
  end contact;

  function project "Evaluate all ordinary rows and pyramids, preserving the two partial sums"
    input Real J[:,3,:];
    input Integer column[size(J,1),size(J,3)], edges[size(J,1)];
    input Real mu[size(J,1)], v[:];
    input Integer capacity;
    output Real result[capacity];
  protected
    Real a[3], b[3];
    Integer r, i, d;
  algorithm
    r := 1;
    result := zeros(capacity);
    for g in 1:size(edges,1) loop
      if edges[g] == 0 then
        break;
      end if;
      assert((edges[g] == 1 or edges[g] == 4) and r+edges[g]-1 <= capacity,
        "Expected a limit, normal or four-edge pyramid within the row budget");
      a := zeros(3);
      b := zeros(3);
      for k in 1:size(column,2) loop
        i := column[g,k];
        if i == 0 then
          break;
        end if;
        for j in 1:3 loop
          if mod(k,2) == 1 then
            a[j] := fma(J[g,j,k],v[i],a[j]);
          else
            b[j] := fma(J[g,j,k],v[i],b[j]);
          end if;
        end for;
      end for;
      a := a+b;
      result[r] := a[1];
      if edges[g] == 4 then
        for t in 1:4 loop
          d := if t <= 2 then 2 else 3;
          result[r+t-1] := fma(if mod(t,2) == 1 then mu[g] else -mu[g],a[d],a[1]);
        end for;
      end if;
      r := r+edges[g];
    end for;
  end project;

  function pullback "Generalized force from row forces, paired with project"
    input Real J[:,3,:];
    input Integer column[size(J,1),size(J,3)], edges[size(J,1)];
    input Real mu[size(J,1)], forces[:];
    input Integer dofs;
    output Real result[dofs];
  protected
    Real n, t, u;
    Integer r, i;
  algorithm
    r := 1;
    result := zeros(dofs);
    for g in 1:size(edges,1) loop
      if edges[g] == 0 then
        break;
      end if;
      n := forces[r];
      t := 0;
      u := 0;
      if edges[g] == 4 then
        n := n+forces[r+1]+forces[r+2]+forces[r+3];
        t := mu[g]*(forces[r]-forces[r+1]);
        u := mu[g]*(forces[r+2]-forces[r+3]);
      end if;
      for k in 1:size(column,2) loop
        i := column[g,k];
        if i == 0 then
          break;
        end if;
        result[i] := result[i]+fma(u,J[g,3,k],fma(n,J[g,1,k],t*J[g,2,k]));
      end for;
      r := r+edges[g];
    end for;
  end pullback;

  function curvatures "Five independent entries of each active contact's symmetric 3 by 3 block"
    input Integer edges[:];
    input Real mu[size(edges,1)], weight[:], residual[size(weight,1)];
    output Real blocks[size(edges,1),5];
  protected
    Real D[4];
    Integer r;
  algorithm
    blocks := zeros(size(edges,1),5);
    r := 1;
    for g in 1:size(edges,1) loop
      if edges[g] == 0 then
        break;
      end if;
      assert((edges[g] == 1 or edges[g] == 4) and r+edges[g]-1 <= size(weight,1),
        "Invalid active set in the constraint Hessian");
      D := zeros(4);
      for k in 1:4 loop
        if k <= edges[g] then
          if residual[r] < 0 then
            D[k] := weight[r];
          end if;
          r := r+1;
        end if;
      end for;
      blocks[g,1] := D[1]+D[2]+D[3]+D[4];
      blocks[g,2] := mu[g]*(D[1]-D[2]);
      blocks[g,3] := mu[g]*mu[g]*(D[1]+D[2]);
      blocks[g,4] := mu[g]*(D[3]-D[4]);
      blocks[g,5] := mu[g]*mu[g]*(D[3]+D[4]);
    end for;
  end curvatures;

  function hessian "Add active J' D J, grouping equal world supports before updating the mass matrix"
    input Real mass[:,:];
    input Real J[:,3,:];
    input Integer column[size(J,1),size(J,3)], edges[size(J,1)];
    input Real mu[size(J,1)], weight[:], residual[size(weight,1)];
    input Integer limits = 0 "Number of single-DOF rows before the first contact";
    output Real H[size(mass,1),size(mass,1)];
  protected
    Real C[size(J,1),5], partialSum[size(J,3),size(J,3)];
    Real n, t, u, a, b, c;
    Boolean pending[size(J,1)], same, world;
    Integer i, j, last;
  algorithm
    assert(size(mass,2)==size(mass,1), "Expected a square mass");
    assert(limits >= 0 and limits <= size(edges,1), "Invalid joint limit count");
    H := mass;
    C := curvatures(edges,mu,weight,residual);
    for g in 1:size(edges,1) loop
      pending[g] := C[g,1] > 0;
    end for;
    // Body pairs cancel their common root. A world contact retains the
    // complete chain, so equality of those columns identifies its body.
    for pass in 1:3 loop
      for g in 1:size(edges,1) loop
        if edges[g] == 0 then
          break;
        end if;
        world := column[g,1] == 1 and g > limits;
        if pending[g] and pass == (if g <= limits then 1 else if world then 2 else 3) then
          partialSum := zeros(size(J,3),size(J,3));
          last := if world then min(size(edges,1),g+31-mod(g-limits-1,32)) else g;
          for h in g:size(edges,1) loop
            if h > last or edges[h] == 0 then
              break;
            end if;
            same := pending[h];
            if same and h > g then
              for k in 1:size(column,2) loop
                if column[g,k] <> column[h,k] then
                  same := false;
                  break;
                end if;
              end for;
            end if;
            if same then
              pending[h] := false;
              for l in 1:size(column,2) loop
                if column[g,l] == 0 then
                  break;
                end if;
                n := J[h,1,l];
                t := J[h,2,l];
                u := J[h,3,l];
                a := fma(C[h,4],u,fma(C[h,1],n,C[h,2]*t));
                b := fma(C[h,2],n,C[h,3]*t);
                c := fma(C[h,4],n,C[h,5]*u);
                for k in l:size(column,2) loop
                  if column[g,k] == 0 then
                    break;
                  end if;
                  partialSum[k,l] := fma(J[h,3,k],c,fma(J[h,2,k],b,fma(J[h,1,k],a,partialSum[k,l])));
                end for;
              end for;
            end if;
          end for;
          for k in 1:size(column,2) loop
            i := column[g,k];
            if i == 0 then
              break;
            end if;
            for l in 1:k loop
              j := column[g,l];
              H[i,j] := H[i,j]+partialSum[k,l];
              H[j,i] := H[i,j];
            end for;
          end for;
        end if;
      end for;
    end for;
  end hessian;

  function assemble "Floating tree and free bodies with joint limits and dimension 1 or 3 contacts"
    input Integer capacity, parent[:];
    input Real position[:,3], rootRotation[:,3], axis[size(parent,1)-1,3];
    input Real bodyWeight[size(position,1)], hingeWeight[size(parent,1)-1];
    input Real hingePosition[size(parent,1)-1], bounds[size(parent,1)-1,2];
    input Real velocity[:];
    input Integer contacts, pair[:,2], dimension[size(pair,1)];
    input Real point[size(pair,1),3], frame[size(pair,1),3,3];
    input Real friction[size(pair,1)], distance[size(pair,1)];
    input Real solref[2], solimp[5], step;
    input Integer width = size(velocity,1);
    input Real impedanceRatio = 1;
    output Real J[size(pair,1)+size(hingeWeight,1),3,width];
    output Integer column[size(J,1),width], edges[size(J,1)];
    output Real mu[size(J,1)], weight[capacity], reference[capacity];
    output Integer rows, limits;
  protected
    Real contactRows[3,width];
    Integer contactColumns[width];
    Real left, right, inv, m, gap[size(J,1)], inverseWeight[size(J,1)];
    Real speed[capacity], k, damping, D;
    Integer g, b;
  algorithm
    assert(size(velocity,1) == size(parent,1)+5+6*(size(position,1)-size(parent,1)), "Velocity dimension does not match the forest");
    assert(0 <= contacts and contacts <= size(pair,1) and impedanceRatio > 0,
      "Invalid number of contacts or friction impedance ratio");
    J := zeros(size(J,1),3,width);
    column := fill(0,size(J,1),width);
    edges := fill(0,size(J,1));
    mu := zeros(size(J,1));
    inverseWeight := zeros(size(J,1));
    gap := zeros(size(J,1));
    weight := zeros(capacity);
    reference := zeros(capacity);
    limits := 0;
    for i in 1:size(hingeWeight,1) loop
      left := hingePosition[i]-bounds[i,1];
      right := bounds[i,2]-hingePosition[i];
      if min(left,right) < 0 then
        limits := limits+1;
        J[limits,1,1] := if left < right then 1 else -1;
        column[limits,1] := i+6;
        edges[limits] := 1;
        gap[limits] := min(left,right);
        inverseWeight[limits] := hingeWeight[i];
      end if;
    end for;
    for c in 1:size(pair,1) loop
      if c > contacts then
        break;
      end if;
      assert(dimension[c] == 1 or dimension[c] == 3, "Unsupported contact dimension");
      g := limits+c;
      (contactRows,contactColumns) := contact(parent,pair[c,:],position,rootRotation,axis,
        point[c,:],frame[c,:,:],width);
      J[g,:,:] := contactRows;
      column[g,:] := contactColumns;
      inv := 0;
      for side in 1:2 loop
        b := pair[c,side];
        if b > 0 then
          inv := inv+bodyWeight[b];
        end if;
      end for;
      if dimension[c] == 3 then
        m := friction[c];
        mu[g] := m;
        edges[g] := 4;
        inv := fma(m*m,inv,inv)*2*m*m/impedanceRatio;
      else
        edges[g] := 1;
      end if;
      inverseWeight[g] := inv;
      gap[g] := distance[c];
    end for;
    speed := project(J,column,edges,mu,velocity,capacity);
    rows := 0;
    for groupIndex in 1:size(edges,1) loop
      if edges[groupIndex] == 0 then
        break;
      end if;
      (k,damping,D) := coefficients(solref,solimp,gap[groupIndex],step,inverseWeight[groupIndex]);
      for e in 1:4 loop
        if e > edges[groupIndex] then
          break;
        end if;
        rows := rows+1;
        weight[rows] := D;
        reference[rows] := if groupIndex <= limits then fma(-k,gap[groupIndex],-damping*speed[rows])
          else fma(-damping,speed[rows],-k*gap[groupIndex]);
      end for;
    end for;
  end assemble;

  annotation(Documentation(info="<html>
<p>Each block stores the indices of its supported velocities in ascending
order and a column for each of the three contact directions. A zero index
terminates a partially filled block. A single edge represents either a
hinge limit or a frictionless contact. A friction pyramid projects the
normal plus and minus each scaled tangent. Zero edges terminate the
block list. The expanded vectors use increasing block and edge order.</p>
<p>Adapted into Modelica from the G1 forward contact calculations in
NablaEngine. The tree and row capacities are supplied by the caller.</p>
</html>"));
end PyramidBlocks;
