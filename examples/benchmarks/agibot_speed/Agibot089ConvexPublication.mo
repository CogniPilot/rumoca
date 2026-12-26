// SPDX-License-Identifier: Apache-2.0
// Deterministic contact ordering adapted from MuJoCo Warp 4.1.0, sort.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089ConvexPublication "Material and stable endpoint order for an implicit convex manifold"
  import P = Agibot089PlaneCapsule;

  function publish
    input Integer priority[2], dimensions[2];
    input Real margin1, margin2, friction[2,3], reference[2,2], impedance[2,5];
    input Real records[26] "Count, distance/position by collision ID, and shared frame";
    output Real values[18] "Material followed by ordered zero-based collision IDs";
  protected
    Integer count, rank;
    Real contacts[4,4];
  algorithm
    values := zeros(18);
    values[1:14] := P.implicitMaterial(priority,dimensions,margin1,margin2,friction,reference,impedance);
    count := integer(records[1]);
    contacts := zeros(4,4);
    for i in 1:4 loop
      for j in 1:4 loop
        contacts[i,j] := records[1+4*(i-1)+j];
      end for;
    end for;
    for i in 1:4 loop
      if i > count then
        break;
      end if;
      rank := 1;
      for j in 1:4 loop
        if j > count then
          break;
        end if;
        if P.secondEndpointFirst(contacts[i,:],contacts[j,:]) or
            (j < i and not P.secondEndpointFirst(contacts[j,:],contacts[i,:])) then
          rank := rank+1;
        end if;
      end for;
      values[14+rank] := i-1;
    end for;
  end publish;

  input Integer priority[2] = {0,0}, dimensions[2] = {3,3};
  input Real margin1 = 0, margin2 = 0, friction[2,3] = ones(2,3);
  input Real reference[2,2] = ones(2,2), impedance[2,5] = ones(2,5);
  input Real records[26] = zeros(26);
  output Real values[18] = publish(priority,dimensions,margin1,margin2,friction,reference,impedance,records);
end Agibot089ConvexPublication;
