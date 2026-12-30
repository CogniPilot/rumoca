// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Adapted from MuJoCo Warp 3.8.1 collision_convex.py, _hfield_filter
// and ccd_hfield_kernel_builder, for axis-aligned fields and zero margins.
within;
model BacklashHeightField "Velocity2 height field against a convex foot mesh"
  import C = Agibot089ConvexSupport;
  import P = PollenConvex;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function centerCheck "Reject a disjoint sphere before starting any vertex walks"
    input Real origin[3], lengths[4], position[3], radius;
    output Real center[4] "Local position, then the overlap flag";
  protected
    Real low[3];
  algorithm
    center := zeros(4);
    center[1:3] := position-origin;
    low := {-lengths[1],-lengths[2],-lengths[4]};
    for axis in 1:3 loop
      if center[axis]-radius > lengths[axis] or center[axis]+radius < low[axis] then
        return;
      end if;
    end for;
    center[4] := 1;
  end centerCheck;

  function supportBound "The six extrema are independent. All searches begin with empty caches."
    input Real center[4], orientation[3,3], mesh[:,3];
    input Integer neighbors[:,:], slot "Zero based, high then low per axis";
    output Real bound[1];
  protected
    Integer axis;
    Real direction[3], hit[4];
  algorithm
    axis := 1+div(slot,2);
    direction := zeros(3);
    direction[axis] := 1;
    hit := P.support(if mod(slot,2) == 0 then direction else -direction,
        center[1:3],orientation,mesh,neighbors,-1);
    bound[1] := hit[axis+1];
  end supportBound;

  function subgrid "Local foot pose, inclusive grid corners and minimum support height"
    input Real center[4], lengths[4], bounds[6];
    output Real window[8];
  protected
    Real low[3], high[3], scale;
  algorithm
    window := zeros(8);
    low := {-lengths[1],-lengths[2],-lengths[4]};
    high := zeros(3);
    for axis in 1:3 loop
      if bounds[2*axis] > lengths[axis] or bounds[2*axis-1] < low[axis] then
        return;
      end if;
      high[axis] := bounds[2*axis-1];
      low[axis] := bounds[2*axis];
    end for;
    window[1:3] := center[1:3];
    for axis in 1:2 loop
      scale := 39.5/lengths[axis];
      window[2*axis+2] := max(0.0,floor((low[axis]+lengths[axis])*scale));
      window[2*axis+3] := min(79.0,ceil((high[axis]+lengths[axis])*scale));
    end for;
    window[8] := low[3];
  end subgrid;

  function triangle "Two adjacent triangular prisms in the reference strip order"
    input Real lengths[4], heights[3], bottom;
    input Integer cell[3] "Column and row of lower left sample, then half of cell";
    output Real shape[7,3] "Six prism vertices followed by the initial GJK center";
  protected
    Integer column, row, slot;
    Real dx, dy;
  algorithm
    dx := (2*lengths[1])/79;
    dy := (2*lengths[2])/79;
    shape := zeros(7,3);
    for i in 1:3 loop
      slot := i+cell[3];
      column := if slot < 3 then cell[1] else cell[1]+1;
      row := if slot == 1 or slot == 3 then cell[2]+1 else cell[2];
      // The sm_86 height-field kernel contracts both coordinate offsets.
      // Rounding before subtracting the half length changes the witness normal.
      shape[i,:] := {fusedMultiplyAdd(dx,column,-lengths[1]),
        fusedMultiplyAdd(dy,row,-lengths[2]),-lengths[4]};
      shape[3+i,:] := {shape[i,1],shape[i,2],heights[i]*lengths[3]};
    end for;
    if shape[4,3] < bottom and shape[5,3] < bottom and shape[6,3] < bottom then
      shape[1,3] := 0;
      return;
    end if;
    for i in 1:6 loop
      shape[7,:] := shape[7,:]+shape[i,:];
    end for;
    shape[7,:] := shape[7,:]*(1.0/6.0);
  end triangle;

  function intersect "Cache every witness, including positive distances, before selection"
    input Real shape[7,3], position[3], orientation[3,3], mesh[:,3];
    input Integer neighbors[:,:];
    input Real epsilon, origin[3];
    output Real witness[8];
  protected
    Real hit[33], frame[3,3];
  algorithm
    witness := zeros(8);
    if shape[1,3] < 0 then
      hit := P.ccd(shape[7,:],position,identity(3),orientation,shape[1:6,:],mesh,
        fill(-1,0,1),neighbors,epsilon,1);
      if hit[9] > 0 then
        witness[1] := hit[1];
        witness[2:4] := 0.5*(hit[2:4]+hit[5:7])+origin;
        frame := C.ccdContactFrame(hit[2:4]-hit[5:7]);
        witness[5:7] := frame[1,:];
        witness[8] := 1;
      end if;
    end if;
  end intersect;

  function selectContacts "Deepest witness then the most separated point, line and triangle"
    input Real points[50,8];
    input Integer count;
    output Real contacts[4,14];
  protected
    Integer selected[4], best;
    Real normal[3], base[3], second[3], third[3], delta[3], frame[3,3];
    Real merit, maximum;
  algorithm
    selected := fill(0,4);
    contacts := zeros(4,14);
    base := zeros(3);
    second := zeros(3);
    third := zeros(3);
    normal := zeros(3);
    for rank in 1:4 loop
      best := 0;
      maximum := -1.0e10;
      for i in 1:50 loop
        if i > count then
          break;
        end if;
        if i <> selected[1] and i <> selected[2] and i <> selected[3] then
          delta := points[i,2:4]-base;
          if rank == 1 then
            merit := -points[i,1];
          elseif rank == 2 then
            merit := sqrt(C.projection(delta,delta));
          elseif rank == 3 then
            merit := abs(C.projection(delta,C.projectedCross(normal,base-second)));
          else
            merit := abs(C.projection(delta,C.projectedCross(normal,base-third)))+
              abs(C.projection(second-points[i,2:4],C.projectedCross(normal,second-third)));
          end if;
          if merit > maximum then
            maximum := merit;
            best := i;
          end if;
        end if;
      end for;
      if best == 0 or (rank > 1 and maximum > 0 and maximum < 1.0e-3) then
        break;
      end if;
      selected[rank] := best;
      if rank == 1 then
        base := points[best,2:4];
        normal := points[best,5:7];
      elseif rank == 2 then
        second := points[best,2:4];
      elseif rank == 3 then
        third := points[best,2:4];
      end if;
      frame := C.ccdContactFrame(points[best,5:7]);
      contacts[rank,1:4] := points[best,1:4];
      contacts[rank,5] := rank-1;
      for axis in 1:3 loop
        contacts[rank,3*axis+3:3*axis+5] := frame[axis,:];
      end for;
    end for;
  end selectContacts;

  input Real origin[3] = zeros(3), lengths[4] = ones(4), position[3] = zeros(3);
  input Real orientation[3,3] = identity(3), radius = 1, vertices[5029,3] = zeros(5029,3);
  input Integer graph[235896,1] = fill(1,235896,1);
  input Real heights[3] = zeros(3), bottom = 0;
  input Integer cell[3] = fill(0,3);
  input Real shape[7,3] = zeros(7,3), tolerance = 1e-6, points[50,8] = zeros(50,8);
  input Integer count = 0;
  input Real localCenter[4] = zeros(4), limits[6] = zeros(6);
  input Integer slot = 0;
  output Real midpoint[4] = centerCheck(origin,lengths,position,radius);
  output Real bound[1] = supportBound(localCenter,orientation,vertices,graph,slot);
  output Real window[8] = subgrid(localCenter,lengths,limits);
  output Real prism[7,3] = triangle(lengths,heights,bottom,cell);
  output Real witness[8] = intersect(shape,position,orientation,vertices,graph,tolerance,origin);
  output Real contacts[4,14] = selectContacts(points,count);
end BacklashHeightField;
