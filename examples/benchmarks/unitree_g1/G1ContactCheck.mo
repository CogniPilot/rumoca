// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1ContactCheck "Untimed contact and active Jacobian inspection on recorded states"
  import G1 = RumPakStd.Entities.UnitreeG1;
  import Rig = RumPakStd.Entities.UnitreeG1.Data;
  import Tree = Rumoca.MultiBodyLie;

  function evaluate
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[5571];
  protected
    Real position[30,3], orientation[30,4], axis[29,3], rotation[30,3,3];
    Real gap[64], point[64,3], basis[64,3,3], muContact[64];
    Integer ids[64], slots[64], bodies[64,2], dimension[64];
    Real J[93,3,16], mu[93], weight[192], reference[192];
    Integer column[93,16], edges[93], contacts, rows, limits, offset;
  algorithm
    assert(friction >= 0 and Rig.maxContactColumns == 16, "Invalid G1 contact fixture");
    (position,orientation,axis,rotation) := Tree.FusedKinematics.poses(Rig.parent,
      Rig.offset,Rig.mountOrientation,Rig.axis,q,DeviceRounding.inverseNorm(q[4:7]));
    (contacts,ids,slots,gap,bodies,dimension,point,basis,muContact) :=
      G1.Constrained.manifold(position,orientation,friction);
    (J,column,edges,mu,weight,reference,rows,limits) := Tree.PyramidBlocks.assemble(192,
      Rig.parent,position,rotation[1,:,:],axis,Rig.bodyInvWeight,Rig.hingeInvWeight,
      q[8:36],Rig.jointRange,v,contacts,bodies,dimension,point,basis,muContact,gap,
      Rig.solref,Rig.solimp,Rig.stepSize,Rig.maxContactColumns);
    state := zeros(5571);
    state[1:3] := {1.0*contacts,1.0*rows,1.0*limits};
    state[4:195] := weight;
    state[196:387] := reference;
    // Each active point carries its identity, signed gap, world position,
    // local frame, support columns and three compact Jacobian rows.
    for c in 1:64 loop
      if c > contacts then
        break;
      end if;
      state[387+c] := 1.0*slots[c];
      offset := 451+80*(c-1);
      state[offset+1] := 1.0*ids[c]-1;
      state[offset+2] := 1.0*dimension[c];
      state[offset+4] := gap[c];
      for k in 1:16 loop
        if column[limits+c,k] <> 0 then
          state[offset+3] := 1.0*k;
          state[offset+16+k] := 1.0*column[limits+c,k];
        end if;
      end for;
      for j in 1:3 loop
        state[offset+4+j] := point[c,j];
        for k in 1:3 loop
          state[offset+7+(j-1)*3+k] := basis[c,j,k];
        end for;
        for k in 1:16 loop
          state[offset+32+(j-1)*16+k] := J[limits+c,j,k];
        end for;
      end for;
    end for;
  end evaluate;

  input Real q[36] = Rig.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[5571];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    result = evaluate(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1ContactCheck;
