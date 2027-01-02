// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package ConvexPairs "Contact witnesses for an ordered set of convex collider pairs"
  record ColliderData "Body-local vertex hulls with a sphere sweep and explicit collision pairs"
    parameter Integer shapes(min=0)=0 annotation(Evaluate=true);
    parameter Integer maxVertices(min=1)=1 annotation(Evaluate=true);
    parameter Integer pairs(min=0)=0 annotation(Evaluate=true);
    parameter Integer packedVertexCount(min=0)=0 annotation(Evaluate=true);
    parameter Integer body[shapes] "One-based body for each collider";
    parameter Integer pair[pairs,2] "Allowed pairs of one-based collider indices";
    parameter Real center[shapes,3](each unit="m");
    parameter Real bound[shapes](each unit="m",each min=0) "Bounding radius about the collider center";
    parameter Real sweep[shapes](each unit="m",each min=0) "Positive for a sphere or a capsule with its endpoints in the first two vertex rows";
    parameter Real vertices[if packedVertexCount>0 then 1 else shapes,maxVertices,3](each unit="m")
      "Padded hulls for legacy models, with one unused row when a packed table is supplied";
    parameter Real packedVertices[packedVertexCount+1,3](each unit="m")
      "Packed hulls followed by an unused row";
    parameter Integer vertexStart[shapes+1]
      "One-based start of each packed hull followed by an end sentinel";
    annotation(Documentation(info="<html>
<p>Store centres, vertices, bounding radii and sweep radii in body-local metres. Both
body and collider indices start at one. For packed storage, <code>vertexStart</code>
needs one more entry than the number of shapes. The final entry marks the end of the
last hull, leaving an unused vertex row.</p>
</html>"));
  end ColliderData;

  record Colliders "Construct a hull table with optional packed storage"
    extends ColliderData(
      packedVertices=zeros(packedVertexCount+1,3),
      vertexStart=fill(1,shapes+1));
  end Colliders;

  function broadPhase "Test independent pairs of enclosing spheres in input order"
    input Real centreA[:,3];
    input Real centreB[size(centreA,1),3];
    input Real radiusA[size(centreA,1)];
    input Real radiusB[size(centreA,1)];
    input Boolean includeTouching=true;
    output Boolean overlap[size(centreA,1)];
  algorithm
    overlap:={Rumoca.Collision.sphereBoundsOverlap(
      centreA[i,:],radiusA[i],centreB[i,:],radiusB[i],includeTouching)
      for i in 1:size(centreA,1)};
    annotation(Documentation(info="<html>
<p>Each output describes the two spheres in the corresponding input row. With centres 3 m
apart and radii 1 m and 2 m, the spheres touch. The default includes this pair. Set
<code>includeTouching = false</code> to require overlap. A positive result still needs
a shape-level test.</p>
</html>"));
  end broadPhase;

  function appendSelfContacts "Fill unused contact slots with Modelica convex self-collision witnesses"
    input ColliderData geometry;
    input Real position[:,3];
    input Real rotation[size(position,1),3,3];
    input Integer externalCount;
    input Real externalPoint[:,3];
    input Real externalNormal[size(externalPoint,1),3];
    input Real externalGap[size(externalPoint,1)];
    input Integer externalBody[size(externalPoint,1)];
    input Integer externalOther[size(externalPoint,1)];
    output Real point[size(externalPoint,1),3];
    output Real normal[size(externalPoint,1),3];
    output Real gap[size(externalPoint,1)];
    output Integer body[size(externalPoint,1)];
    output Integer other[size(externalPoint,1)];
    output Integer count;
  protected
    Real center[geometry.shapes,3];
    Real hitA[3];
    Real hitB[3];
    Real n[3];
    Real delta[3];
    Real distance;
    Integer a;
    Integer b;
    Integer linkA;
    Integer linkB;
    Integer pairIndex;
    Integer slot;
    Boolean converged;
  algorithm
    point:=externalPoint;
    normal:=externalNormal;
    gap:=externalGap;
    body:=externalBody;
    other:=externalOther;
    count:=externalCount;
    for i in 1:geometry.shapes loop
      center[i,:]:=position[geometry.body[i],:]+rotation[geometry.body[i],:,:]*geometry.center[i,:];
    end for;
    pairIndex:=0;
    for k in 1:geometry.pairs loop
      (pairIndex,a,b,delta):=nextOverlap(geometry.pair,geometry.bound,center,pairIndex);
      if pairIndex == 0 then
        break;
      end if;
      linkA:=geometry.body[a];
      linkB:=geometry.body[b];
      (distance,hitA,hitB,n,converged):=selfCollisionWitness(geometry,a,b,
        position[linkA,:],rotation[linkA,:,:],position[linkB,:],rotation[linkB,:,:],delta);
      if converged and distance < 0 and n*n > 0.5 then
        slot:=0;
        if count < size(point,1) then
          count:=count+1;
          slot:=count;
        else
          for i in 1:size(point,1) loop
            if i > externalCount and gap[i] > distance then
              if slot == 0 then
                slot:=i;
              elseif gap[i] > gap[slot] then
                slot:=i;
              end if;
            end if;
          end for;
        end if;
        if slot > 0 then
          point[slot,:]:=(hitA+hitB)/2;
          normal[slot,:]:=n;
          gap[slot]:=distance;
          body[slot]:=linkA;
          other[slot]:=linkB;
        end if;
      end if;
    end for;
  end appendSelfContacts;

protected
  function nextOverlap "Find the next bounding-sphere overlap in pair order"
    input Integer pairs[:,2];
    input Real bound[:];
    input Real center[size(bound,1),3];
    input Integer previous;
    output Integer index;
    output Integer a;
    output Integer b;
    output Real delta[3];
  protected
    Integer candidate;
  algorithm
    index:=0;
    a:=0;
    b:=0;
    delta:=zeros(3);
    // Advancing from the last accepted pair visits each candidate once while
    // the contact slots and narrow-phase buffers stay outside this scan.
    for offset in 1:size(pairs,1) loop
      candidate:=previous+offset;
      if candidate > size(pairs,1) then
        break;
      end if;
      a:=pairs[candidate,1];
      b:=pairs[candidate,2];
      if Rumoca.Collision.sphereBoundsOverlap(center[a,:],bound[a],center[b,:],bound[b],includeTouching=false) then
        delta:=center[a,:]-center[b,:];
        index:=candidate;
        return;
      end if;
    end for;
  end nextOverlap;

  function selfCollisionWitness "Evaluate one overlapping pair with private vertex buffers"
    input ColliderData geometry;
    input Integer a;
    input Integer b;
    input Real positionA[3];
    input Real rotationA[3,3];
    input Real positionB[3];
    input Real rotationB[3,3];
    input Real delta[3];
    output Real distance;
    output Real hitA[3];
    output Real hitB[3];
    output Real n[3];
    output Boolean converged;
  protected
    Real verticesA[geometry.maxVertices,3];
    Real verticesB[geometry.maxVertices,3];
    Real shapeA[7];
    Real shapeB[7];
    Rumoca.Collision.ContactPoint primitive;
    Integer countA;
    Integer countB;
    Integer endpoint;
    Boolean capsulePair;
  algorithm
    capsulePair:=geometry.sweep[a] > 0 and geometry.sweep[b] > 0;
    endpoint:=min(2,geometry.maxVertices);
    (verticesA,countA):=transformHull(geometry,a,positionA,rotationA,capsulePair);
    (verticesB,countB):=transformHull(geometry,b,positionB,rotationB,capsulePair);
    if capsulePair then
      primitive:=Rumoca.Collision.capsuleEndpoints(
        cat(1,verticesA[1,:],verticesA[endpoint,:],{geometry.sweep[a]}),
        cat(1,verticesB[1,:],verticesB[endpoint,:],{geometry.sweep[b]}));
      distance:=primitive.gap;
      hitA:=primitive.armA;
      hitB:=primitive.armB;
      n:=primitive.n;
      converged:=true;
    else
      shapeA:={0,0,0,geometry.sweep[a],0,0,-2};
      shapeB:={0,0,0,geometry.sweep[b],0,0,-2};
      (distance,hitA,hitB,n,converged,,):=Rumoca.Collision.ConvexPolytope.signedDistanceWithFeatures(
        verticesA,verticesB,delta,1e-5,40,false,shapeA=shapeA,shapeB=shapeB,
        vertexCountA=countA,vertexCountB=countB);
    end if;
  end selfCollisionWitness;

  function transformHull "Transform the active hull prefix, or just its capsule endpoints"
    input ColliderData geometry;
    input Integer collider;
    input Real position[3];
    input Real rotation[3,3];
    input Boolean endpointsOnly;
    output Real vertices[geometry.maxVertices,3];
    output Integer count;
  protected
    Integer first;
    Integer last;
    Integer limit;
  algorithm
    vertices:=zeros(geometry.maxVertices,3);
    limit:=if endpointsOnly then min(2,geometry.maxVertices) else geometry.maxVertices;
    if geometry.packedVertexCount > 0 then
      first:=geometry.vertexStart[collider];
      last:=geometry.vertexStart[collider+1]-1;
      assert(first >= 1 and first <= last and last <= geometry.packedVertexCount,
        "Invalid packed collision hull range");
      count:=if endpointsOnly then limit else min(limit,last-first+1);
      for v in 1:geometry.maxVertices loop
        if v > count then
          break;
        end if;
        vertices[v,:]:=position+rotation*geometry.packedVertices[min(first+v-1,last),:];
      end for;
    else
      count:=limit;
      for v in 1:geometry.maxVertices loop
        if v > count then
          break;
        end if;
        vertices[v,:]:=position+rotation*geometry.vertices[collider,v,:];
      end for;
    end if;
  end transformHull;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Collision.ConvexPairs.ColliderData\">ColliderData</a> to
specify which shapes may interact. The pair table indexes shapes, while the body table
assigns each shape to its owner.
<a href=\"modelica://Rumoca.Collision.ConvexPairs.broadPhase\">broadPhase</a> can rule
out separated bounding spheres before a more expensive test against the actual hulls.</p>
</html>"));
end ConvexPairs;
