// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package TriangulatedDeck "Indexed one-sided contact with finite walking surfaces"
  function surface "Highest triangle at a horizontal point, with its actual normal"
    input Real facets[:,9] "Three local ENU vertices per counterclockwise facet";
    input Real xy[2];
    input Real gridMinimum[2];
    input Real cellSize;
    input Integer cells[2];
    input Integer cellFirst[:];
    input Integer cellFacets[:];
    output Boolean found;
    output Real height;
    output Real normal[3];
    output Integer facet;
  protected
    Integer column;
    Integer row;
    Integer bin;
    Integer candidate;
    Integer i;
    Real a[3];
    Real b[3];
    Real c[3];
    Real n[3];
    Real z;
    Real point[3];
  algorithm
    assert(size(cellFirst,1)==product(cells)+1 and min(cells)>0 and cellSize>0,
      "Deck grid dimensions and cell offsets must agree");
    found := false;
    height := 0;
    normal := zeros(3);
    facet := 0;
    column := 1 + integer(floor((xy[1] - gridMinimum[1])/cellSize));
    row := 1 + integer(floor((xy[2] - gridMinimum[2])/cellSize));
    if column < 1 or column > cells[1] or row < 1 or row > cells[2] then
      return;
    end if;
    bin := (row-1)*cells[1]+column;
    i := cellFirst[bin];
    while i<cellFirst[bin+1] loop
      candidate := cellFacets[i];
      a := facets[candidate,1:3];
      b := facets[candidate,4:6];
      c := facets[candidate,7:9];
      n := cross(b-a, c-a);
      z := a[3] - (n[1]*(xy[1]-a[1]) + n[2]*(xy[2]-a[2]))/n[3];
      point := {xy[1],xy[2],z};
      if (not found or z > height) and inside(point, a, b, c, n) then
        found := true;
        height := z;
        normal := n/sqrt(n*n);
        facet := candidate;
      end if;
      i := i+1;
    end while;
  end surface;

  function prepareCellPlanes "Bound the supporting planes in each cell of an immutable facet grid"
    input Real facets[:,9];
    input Real gridMinimum[2];
    input Real cellSize;
    input Integer cells[2];
    input Integer cellFirst[:];
    input Integer cellFacets[:];
    output Real planes[size(cellFirst,1)-1,4]
      "Per cell: minimum and maximum plane heights, maximum slope, minimum upward normal";
  protected
    Integer cell;
    Integer i;
    Real xy[2];
    Real origin[3];
    Real normal[3];
    Real cornerLow[2];
    Real cornerHigh[2];
    Real low;
    Real high;
    Real slope;
    Real vertical;
  algorithm
    assert(size(cellFirst,1)==product(cells)+1 and min(cells)>0 and cellSize>0,
      "Deck grid dimensions and cell offsets must agree");
    planes := zeros(size(cellFirst,1)-1,4);
    for bin in 1:size(cellFirst,1)-1 loop
      i := cellFirst[bin];
      if i < cellFirst[bin+1] then
        xy := gridMinimum + cellSize * {mod(bin-1,cells[1]),div(bin-1,cells[1])};
        low := Modelica.Constants.inf;
        high := -Modelica.Constants.inf;
        slope := 0;
        vertical := 1;
        while i < cellFirst[bin+1] and vertical>0 loop
          cell := cellFacets[i];
          origin := facets[cell,1:3];
          normal := cross(facets[cell,4:6]-origin,facets[cell,7:9]-origin);
          normal := normal/sqrt(normal*normal);
          if not (normal[3] > 1e-12) then
            // Vertical or downward planes have no bounded upward height chart.
            vertical := 0;
          else
            cornerLow := xy + {if normal[axis]>=0 then cellSize else 0 for axis in 1:2};
            cornerHigh := xy + {if normal[axis]<0 then cellSize else 0 for axis in 1:2};
            low := min(low,origin[3]-(normal[1:2]*(cornerLow-origin[1:2]))/normal[3]);
            high := max(high,origin[3]-(normal[1:2]*(cornerHigh-origin[1:2]))/normal[3]);
            slope := max(slope,sqrt(normal[1:2]*normal[1:2])/normal[3]);
            vertical := min(vertical,normal[3]);
          end if;
          i := i + 1;
        end while;
        if vertical>0 then
          planes[bin,:] := {low,high,slope,vertical};
        end if;
      end if;
    end for;
  end prepareCellPlanes;

  function contacts "Up to three separated witnesses of packed convex hulls on finite facets"
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer firstVertex[:];
    input Integer owner[size(firstVertex,1)];
    input Real meshMount[size(firstVertex,1),3];
    input Real meshOrientation[size(firstVertex,1),4];
    input Real meshRadius[size(firstVertex,1)];
    input Real bodyOrigin[:,3];
    input Real bodyRotation[size(bodyOrigin,1),3,3];
    input Real facets[:,9];
    input Real deckOrigin[3] "Deck local origin in the plant frame";
    input Real gridMinimum[2];
    input Real cellSize;
    input Integer cells[2];
    input Integer cellFirst[:];
    input Integer cellFacets[:];
    input Real deckHeightRange[2];
    input Real maximumHorizontalNormal(min=0,max=1) "Upper bound on each unit normal's horizontal length";
    input Real margin=0;
    input Integer capacity=7;
    input Real cellPlanes[:,4] = zeros(0,4)
      "Optional immutable per-cell plane envelopes returned by prepareCellPlanes";
    output Real point[capacity,3];
    output Real normal[capacity,3];
    output Real gap[capacity];
    output Integer body[capacity];
    output Integer count;
    output Boolean complete "True if all contacts fit";
  protected
    Real center[3];
    Real radius;
    Real rotation[3,3];
    Real localPoint[3,3];
    Real localNormal[3,3];
    Real localGap[3];
    Integer localCount;
    Integer last;
    Integer child;
  algorithm
    assert(size(cellFirst,1)==product(cells)+1 and min(cells)>0 and cellSize>0,
      "Deck grid dimensions and cell offsets must agree");
    assert(size(cellPlanes,1)==0 or size(cellPlanes,1)==size(cellFirst,1)-1,
      "Prepared cell envelopes must describe the supplied facet grid");
    point := zeros(capacity,3);
    normal := zeros(capacity,3);
    gap := zeros(capacity);
    body := fill(1,capacity);
    count := 0;
    complete := true;
    for mesh in 1:size(firstVertex,1) loop
      child := owner[mesh];
      radius := meshRadius[mesh];
      center := bodyOrigin[child,:] - deckOrigin + bodyRotation[child,:,:]*meshMount[mesh,:];
      if radius > 0 and center[3]-radius <= deckHeightRange[2]+margin and
          center[3]+radius >= deckHeightRange[1]-margin then
        last := if mesh < size(firstVertex,1) then firstVertex[mesh+1]-1 else size(vertices,1);
        rotation := bodyRotation[child,:,:]*Rumoca.LieGroups.SO3.Quat.to_DCM(meshOrientation[mesh,:]);
        (localPoint, localNormal, localGap, localCount) := hullContacts(
          vertices, edgeStart, neighbor, firstVertex[mesh], last, center, radius, rotation,
          facets, gridMinimum, cellSize, cells, cellFirst, cellFacets, maximumHorizontalNormal, margin, cellPlanes);
        if count+localCount > capacity then
          complete := false;
          return;
        end if;
        for i in 1:3 loop
          if i>localCount then
            break;
          end if;
          count := count+1;
          point[count,:] := localPoint[i,:]+deckOrigin;
          normal[count,:] := localNormal[i,:];
          gap[count] := localGap[i];
          body[count] := child;
        end for;
      end if;
    end for;
  end contacts;

protected
  function hasReachablePlane "Conservatively reject cells outside the existing facet-plane radius test"
    input Real center[3];
    input Real reach;
    input Integer lower[2];
    input Integer upper[2];
    input Real gridMinimum[2];
    input Real cellSize;
    input Integer cells[2];
    input Integer cellFirst[:];
    input Real cellPlanes[:,4];
    output Boolean reachable;
  protected
    Integer row;
    Integer column;
    Integer bin;
    Real corner[2];
    Real delta[2];
    Real bound[4];
    Real verticalDistance;
    Real roundoff;
  algorithm
    reachable := false;
    row := lower[2];
    while row<=upper[2] and not reachable loop
      column := lower[1];
      while column<=upper[1] and not reachable loop
        bin := (row-1)*cells[1]+column;
        if cellFirst[bin]<cellFirst[bin+1] then
          bound := cellPlanes[bin,:];
          if bound[4]<=0 then
            reachable := true;
          else
            verticalDistance := max(bound[1]-center[3],center[3]-bound[2]);
            roundoff := 1e-12*(1+abs(center[3])+abs(bound[1])+abs(bound[2])+abs(reach));
            if bound[3]>0 then
              // Outside this cell, a plane's height changes by at most its
              // slope times horizontal distance to the cell rectangle.
              corner := gridMinimum + cellSize*{column-1,row-1};
              delta := {max(0,max(corner[i]-center[i],center[i]-corner[i]-cellSize)) for i in 1:2};
              verticalDistance := verticalDistance-bound[3]*sqrt(delta*delta);
              roundoff := roundoff+1e-12*bound[3]*(1+sum(abs(center[1:2]))+sum(abs(corner)));
            end if;
            reachable := not ((verticalDistance-roundoff)*bound[4] > reach);
          end if;
        end if;
        column := column+1;
      end while;
      row := row+1;
    end while;
  end hasReachablePlane;

  function inside "Test the three oriented triangle halfspaces"
    input Real p[3];
    input Real a[3];
    input Real b[3];
    input Real c[3];
    input Real n[3];
    output Boolean contained;
  protected
    Real tolerance;
  algorithm
    tolerance := 1e-12*(n*n);
    contained := n*cross(b-a,p-a)>=-tolerance and n*cross(c-b,p-b)>=-tolerance and n*cross(a-c,p-c)>=-tolerance;
  end inside;

  function hullContacts
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer first;
    input Integer last;
    input Real center[3];
    input Real radius;
    input Real rotation[3,3];
    input Real facets[:,9];
    input Real gridMinimum[2];
    input Real cellSize;
    input Integer cells[2];
    input Integer cellFirst[:];
    input Integer cellFacets[:];
    input Real maximumHorizontalNormal;
    input Real margin;
    input Real cellPlanes[:,4];
    output Real point[3,3];
    output Real normal[3,3];
    output Real gap[3];
    output Integer count;
  protected
    Integer tested[size(facets,1)];
    Real minimum[2];
    Real maximum[2];
    Integer lower[2];
    Integer upper[2];
    Integer unused;
    Real support;
    Real padding;
    Real span;
    Integer bin;
    Integer facet;
    Integer row;
    Integer column;
    Integer i;
    Real triangle[3,3];
    Real n[3];
    Real candidatePoint[3,3];
    Real candidateGap[3];
    Integer candidateCount;
  algorithm
    point := zeros(3,3);
    normal := zeros(3,3);
    gap := zeros(3);
    count := 0;
    // Every tested plane lies within one hull radius of its center. Its
    // witness projection moves by at most two radii along the unit normal.
    padding := (2*radius+margin)*maximumHorizontalNormal;
    if center[1]+radius+padding<gridMinimum[1] or center[1]-radius-padding>gridMinimum[1]+cellSize*cells[1] or
        center[2]+radius+padding<gridMinimum[2] or center[2]-radius-padding>gridMinimum[2]+cellSize*cells[2] then
      return;
    end if;
    for axis in 1:2 loop
      // Only tighten a hull bound when it can exclude a grid cell. Project
      // the bounding sphere onto this world axis, allowing for rounded
      // rotation-matrix rows. The triangle tests still use the exact hull.
      span := radius*sqrt(rotation[axis,:]*rotation[axis,:])+padding+1e-12*(1+radius+abs(center[axis]));
      minimum[axis] := center[axis]-span;
      maximum[axis] := center[axis]+span;
      lower[axis] := max(1, 1+integer(floor((minimum[axis]-gridMinimum[axis])/cellSize)));
      upper[axis] := min(cells[axis], 1+integer(floor((maximum[axis]-gridMinimum[axis])/cellSize)));
    end for;
    if size(cellPlanes,1)>0 then
      if not hasReachablePlane(center,radius+margin,lower,upper,
          gridMinimum,cellSize,cells,cellFirst,cellPlanes) then
        return;
      end if;
    end if;
    for axis in 1:2 loop
      if lower[axis]<upper[axis] then
        (unused,support) := MeshPlane.supportVertex(vertices,edgeStart,neighbor,first,rotation[axis,:]);
        maximum[axis] := center[axis]+support+padding;
        (unused,support) := MeshPlane.supportVertex(vertices,edgeStart,neighbor,first,-rotation[axis,:]);
        minimum[axis] := center[axis]-support-padding;
        lower[axis] := max(1, 1+integer(floor((minimum[axis]-gridMinimum[axis])/cellSize)));
        upper[axis] := min(cells[axis], 1+integer(floor((maximum[axis]-gridMinimum[axis])/cellSize)));
      end if;
    end for;
    tested := zeros(size(facets,1));
    row := lower[2];
    while row<=upper[2] loop
      column := lower[1];
      while column<=upper[1] loop
        bin := (row-1)*cells[1]+column;
        i := cellFirst[bin];
        while i<cellFirst[bin+1] loop
          facet := cellFacets[i];
          if tested[facet]==0 then
            tested[facet] := 1;
            triangle := {facets[facet,1:3],facets[facet,4:6],facets[facet,7:9]};
            if max(triangle[:,1])>=minimum[1] and min(triangle[:,1])<=maximum[1] and
                max(triangle[:,2])>=minimum[2] and min(triangle[:,2])<=maximum[2] then
              n := cross(triangle[2,:]-triangle[1,:],triangle[3,:]-triangle[1,:]);
              n := n/sqrt(n*n);
              (candidatePoint,candidateGap,candidateCount) := facetContacts(
                vertices,edgeStart,neighbor,first,last,center,rotation,radius,triangle,n,margin);
              for witness in 1:3 loop
                if witness>candidateCount then
                  break;
                end if;
                (point,normal,gap,count) := retain(point,normal,gap,count,candidatePoint[witness,:],
                  n,candidateGap[witness],0.09*radius*radius);
              end for;
            end if;
          end if;
          i := i+1;
        end while;
        column := column+1;
      end while;
      row := row+1;
    end while;
  end hullContacts;

  function facetContacts
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer first;
    input Integer last;
    input Real center[3];
    input Real rotation[3,3];
    input Real radius;
    input Real triangle[3,3];
    input Real n[3];
    input Real margin;
    output Real point[3,3];
    output Real gap[3];
    output Integer count;
  protected
    Real possiblePoint[3,3];
    Real possibleGap[3];
    Real possibleCount;
    Real planeGap;
    Real upSupport;
    Integer unused;
    Integer penetratingSupport;
    Real projected[3];
  algorithm
    point := zeros(3,3);
    gap := zeros(3);
    count := 0;
    planeGap := n*(center-triangle[1,:]);
    if abs(planeGap)>radius+margin then
      return;
    end if;
    // A hull wholly below a top facet is outside its one-sided contact region.
    if planeGap<0 then
      (unused,upSupport) := MeshPlane.supportVertex(vertices,edgeStart,neighbor,first,transpose(rotation)*n);
      if planeGap+upSupport<0 then
        return;
      end if;
    end if;
    (possiblePoint,possibleGap,possibleCount,penetratingSupport) := MeshPlane.contactsWithSupport(vertices,edgeStart,neighbor,
      first,center,rotation,radius,triangle[1,:],n,margin);
    for i in 1:3 loop
      if i>possibleCount then
        break;
      end if;
      projected := possiblePoint[i,:]-0.5*possibleGap[i]*n;
      if inside(projected,triangle[1,:],triangle[2,:],triangle[3,:],n) then
        count := count+1;
        point[count,:] := possiblePoint[i,:];
        gap[count] := possibleGap[i];
      end if;
    end for;

    // Away from the unconstrained support, a real hull edge can cross a
    // deck edge even when its endpoints project to opposite sides.
    if count==0 and possibleCount>0 then
      (point,gap,count) := edgeWitnesses(vertices,edgeStart,neighbor,first,last,
        center,rotation,radius,triangle,n,planeGap,margin,penetratingSupport);
    end if;
  end facetContacts;

  function edgeWitnesses
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer first;
    input Integer last;
    input Real center[3];
    input Real rotation[3,3];
    input Real radius;
    input Real triangle[3,3];
    input Real n[3];
    input Real planeGap;
    input Real margin;
    input Integer penetratingSupport;
    output Real point[3,3];
    output Real gap[3];
    output Integer count;
  protected
    Real side[3];
    Real sideDirection[3];
    Real projection;
    Real offset;
    Integer support;
  algorithm
    point := zeros(3,3);
    gap := zeros(3);
    count := 0;
    for k in 1:3 loop
      side := cross(n,triangle[mod(k,3)+1,:]-triangle[k,:]);
      offset := side*(center-triangle[k,:]);
      sideDirection := transpose(rotation)*side;
      // The known hull vertex certifies intersection of this halfspace
      // when it lies inside. Search for the extremum only on the other sides.
      if offset+sideDirection*vertices[penetratingSupport,:] < 0 then
        (support,projection) := MeshPlane.supportVertex(vertices,edgeStart,neighbor,first,sideDirection);
        if offset+projection < -1e-12*(1+abs(offset)+abs(projection)) then
          return;
        end if;
      end if;
    end for;

    // Keep traversal storage local to a hull. Use a smaller fixed workspace
    // for common hull sizes and the complete packed capacity for larger hulls.
    if min(size(vertices,1),2048) >= last - first + 1 then
      (point,gap,count) := clipPenetratingEdges(vertices,edgeStart,neighbor,first,last,
        center,rotation,radius,triangle,n,planeGap,margin,penetratingSupport,min(size(vertices,1),2048));
    else
      (point,gap,count) := clipPenetratingEdges(vertices,edgeStart,neighbor,first,last,
        center,rotation,radius,triangle,n,planeGap,margin,penetratingSupport,size(vertices,1));
    end if;
  end edgeWitnesses;

  function clipPenetratingEdges
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer first;
    input Integer last;
    input Real center[3];
    input Real rotation[3,3];
    input Real radius;
    input Real triangle[3,3];
    input Real n[3];
    input Real planeGap;
    input Real margin;
    input Integer penetratingSupport;
    input Integer capacity;
    output Real point[3,3];
    output Real gap[3];
    output Integer count;
  protected
    Real localNormal[3];
    Real capMargin;
    Boolean cap[capacity];
    Boolean starts[capacity];
    Integer queue[capacity];
    Integer filled;
    Integer read;
    Integer beginVertex;
    Integer endVertex;
    Integer i;
    Integer j;
    Integer edge;
    Integer start;
    Real a[3];
    Real b[3];
    Real ga;
    Real gb;
    Real lowerGap;
    Real shallowestGap;
    Real vertex[3];
    Real depth;
    Real normals[3,3];
    Boolean hit;
  algorithm
    point := zeros(3,3);
    gap := zeros(3);
    count := 0;
    // The sublevel set of a linear coordinate on a convex hull is connected
    // in its edge graph. Expand from minimum signed distance and visit only
    // the edges with at least one endpoint in the penetrating cap. The guard
    // includes roundoff from transforming a vertex before the final gap test.
    localNormal := transpose(rotation)*n;
    capMargin := margin+1e-12*(1+abs(planeGap)+radius);
    cap := fill(false,capacity);
    starts := fill(false,capacity);
    queue := fill(0,capacity);
    queue[1] := penetratingSupport;
    cap[penetratingSupport-first+1] := true;
    read := 1;
    filled := 1;
    beginVertex := last;
    endVertex := first-1;
    while read<=filled loop
      i := queue[read];
      edge := integer(edgeStart[i]);
      while edge<integer(edgeStart[i+1]) loop
        j := integer(neighbor[edge]);
        start := min(i,j);
        starts[start-first+1] := true;
        beginVertex := min(beginVertex,start);
        endVertex := max(endVertex,start);
        if not cap[j-first+1] and planeGap+localNormal*vertices[j,:]<=capMargin then
          filled := filled+1;
          queue[filled] := j;
          cap[j-first+1] := true;
        end if;
        edge := edge+1;
      end while;
      read := read+1;
    end while;

    // Revisit qualifying edges in their original mesh order. The conservative
    // cap changes candidate discovery, while the geometric witnesses retain
    // the original world-space gap, clipping and selection arithmetic.
    normals := zeros(3,3);
    shallowestGap := margin;
    i := beginVertex;
    while i<=endVertex loop
      if starts[i-first+1] then
        a := center+rotation*vertices[i,:];
        ga := n*(a-triangle[1,:]);
        edge := integer(edgeStart[i]);
        while edge<integer(edgeStart[i+1]) loop
          j := integer(neighbor[edge]);
          if j>i and (cap[i-first+1] or cap[j-first+1]) then
            b := center+rotation*vertices[j,:];
            gb := n*(b-triangle[1,:]);
            // A successful clip interpolates between t=0 and t=1. Use the
            // lower endpoint of that exact expression so rounding cannot
            // exclude a candidate that could still replace a witness.
            lowerGap := if ga<=gb then ga else ga+(gb-ga);
            if min(ga,gb)<=margin and (count<3 or lowerGap<shallowestGap) then
              (hit,vertex,depth) := clipEdge(a,b,ga,gb,triangle,n);
              if hit and depth<=margin then
                (point,normals,gap,count) := retain(point,normals,gap,count,
                  vertex-0.5*depth*n,n,depth,0.09*radius*radius);
                shallowestGap := max(gap);
              end if;
            end if;
          end if;
          edge := edge+1;
        end while;
      end if;
      i := i+1;
    end while;
  end clipPenetratingEdges;

  function clipEdge "Intersect a hull edge with the facet's normal extrusion"
    input Real a[3];
    input Real b[3];
    input Real ga;
    input Real gb;
    input Real triangle[3,3];
    input Real n[3];
    output Boolean hit;
    output Real vertex[3];
    output Real gap;
  protected
    Real lower;
    Real upper;
    Real edge[3];
    Real da;
    Real db;
    Real t;
  algorithm
    lower := 0;
    upper := 1;
    hit := false;
    vertex := zeros(3);
    gap := 0;
    for i in 1:3 loop
      edge := triangle[mod(i,3)+1,:]-triangle[i,:];
      da := n*cross(edge,a-triangle[i,:]);
      db := n*cross(edge,b-triangle[i,:]);
      if da<0 and db<0 then
        return;
      elseif da<0 then
        lower := max(lower,da/(da-db));
      elseif db<0 then
        upper := min(upper,da/(da-db));
      end if;
    end for;
    hit := lower<=upper;
    if hit then
      t := if ga<=gb then lower else upper;
      vertex := a+t*(b-a);
      gap := ga+t*(gb-ga);
    end if;
  end clipEdge;

  function retain "Keep a deepest witness per neighborhood, at most three"
    input Real oldPoint[3,3];
    input Real oldNormal[3,3];
    input Real oldGap[3];
    input Integer oldCount;
    input Real p[3];
    input Real n[3];
    input Real g;
    input Real spacingSquared;
    output Real point[3,3];
    output Real normal[3,3];
    output Real gap[3];
    output Integer count;
  protected
    Integer slot;
    Integer shallowest;
    Real separation[3];
  algorithm
    point := oldPoint;
    normal := oldNormal;
    gap := oldGap;
    count := oldCount;
    slot := 0;
    shallowest := 1;
    for i in 1:3 loop
      if i>oldCount then
        break;
      end if;
      separation := p-point[i,:];
      if separation*separation<spacingSquared then
        if g>=gap[i] then
          return;
        end if;
        slot := i;
        break;
      end if;
      if gap[i]>gap[shallowest] then
        shallowest := i;
      end if;
    end for;
    if slot==0 then
      if oldCount<3 then
        count := oldCount+1;
        slot := count;
      elseif g<gap[shallowest] then
        slot := shallowest;
      else
        return;
      end if;
    end if;
    point[slot,:] := p;
    normal[slot,:] := n;
    gap[slot] := g;
  end retain;

  annotation(Documentation(info="<html><p>Each witness lies on a convex hull or hull edge whose orthogonal projection is in the finite deck triangle. The triangle normal defines the unilateral contact. Shared coplanar boundaries do not introduce vertical side normals. Empty cells, authored plank gaps and outside edges have no surface. Hulls entirely under a facet are ignored. This provider considers hull vertices and edges and does not model plank sidewalls or overhanging hull faces that surround an entire deck facet.</p></html>"));
end TriangulatedDeck;
