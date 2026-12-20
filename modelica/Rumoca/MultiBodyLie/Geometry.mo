within Rumoca.MultiBodyLie;
package Geometry "Mesh contact and independent visual attachments on a rigid body's frame"
  record TriangleMesh "Indexed triangle shell in local coordinates, with one-based vertex indices"
    parameter Integer nVertices(min=3)=3;
    parameter Integer nFaces(min=1)=1;
    Real vertices[nVertices,3](each unit="m");
    Integer faces[nFaces,3];
    Boolean closedConvex=false "True for a closed convex solid with all faces wound outward";
  end TriangleMesh;

  record ConvexColliders "Body-local vertex hulls with a sphere sweep and explicit collision pairs"
    parameter Integer shapes(min=0)=0 annotation(Evaluate=true);
    parameter Integer maxVertices(min=1)=1 annotation(Evaluate=true);
    parameter Integer pairs(min=0)=0 annotation(Evaluate=true);
    parameter Integer body[shapes] "One-based body for each collider";
    parameter Integer pair[pairs,2] "Allowed pairs of one-based collider indices";
    parameter Real center[shapes,3](each unit="m");
    parameter Real bound[shapes](each unit="m",each min=0) "Bounding radius about the collider center";
    parameter Real sweep[shapes](each unit="m",each min=0) "Positive for a sphere or a capsule with its endpoints in the first two vertex rows";
    parameter Real vertices[shapes,maxVertices,3](each unit="m") "Repeat the last vertex to pad smaller hulls";
  end ConvexColliders;

  function appendSelfContacts "Fill unused contact slots with Modelica convex self-collision witnesses"
    input ConvexColliders geometry;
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
    Real verticesA[geometry.maxVertices,3];
    Real verticesB[geometry.maxVertices,3];
    Real shapeA[7];
    Real shapeB[7];
    Real faceA[3,3];
    Real faceB[3,3];
    Real hitA[3];
    Real hitB[3];
    Real n[3];
    Real delta[3];
    Real distance;
    Rumoca.Collision.ContactPoint primitive;
    Integer a;
    Integer b;
    Integer linkA;
    Integer linkB;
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
    for k in 1:geometry.pairs loop
      a:=geometry.pair[k,1];
      b:=geometry.pair[k,2];
      delta:=center[a,:]-center[b,:];
      if delta*delta < (geometry.bound[a]+geometry.bound[b])^2 then
        linkA:=geometry.body[a];
        linkB:=geometry.body[b];
        for v in 1:geometry.maxVertices loop
          verticesA[v,:]:=position[linkA,:]+rotation[linkA,:,:]*geometry.vertices[a,v,:];
          verticesB[v,:]:=position[linkB,:]+rotation[linkB,:,:]*geometry.vertices[b,v,:];
        end for;
        if geometry.sweep[a] > 0 and geometry.sweep[b] > 0 then
          primitive:=Rumoca.Collision.capsuleEndpoints(
            cat(1,verticesA[1,:],verticesA[min(2,geometry.maxVertices),:],{geometry.sweep[a]}),
            cat(1,verticesB[1,:],verticesB[min(2,geometry.maxVertices),:],{geometry.sweep[b]}));
          distance:=primitive.gap;
          hitA:=primitive.armA;
          hitB:=primitive.armB;
          n:=primitive.n;
          converged:=true;
        else
          shapeA:={0,0,0,geometry.sweep[a],0,0,-2};
          shapeB:={0,0,0,geometry.sweep[b],0,0,-2};
          (distance,hitA,hitB,n,converged,faceA,faceB):=Rumoca.Collision.ConvexPolytope.signedDistanceWithFeatures(
            verticesA,verticesB,delta,1e-5,40,false,shapeA=shapeA,shapeB=shapeB);
        end if;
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
      end if;
    end for;
  end appendSelfContacts;

  function closestTriangle "Nearest point on a nondegenerate triangle in the same frame as p"
    input Real p[3],a[3],b[3],c[3];
    output Real q[3];
  protected
    Real normal[3],edge[3],start[3],candidate[3],delta[3],best,distance,t;
  algorithm
    normal:=cross(b-a,c-a);
    assert(normal*normal>1e-24,"Degenerate contact triangle");
    q:=p-normal*((p-a)*normal)/(normal*normal);
    if cross(b-a,q-a)*normal<0 or cross(c-b,q-b)*normal<0 or cross(a-c,q-c)*normal<0 then
      q:=a;delta:=p-a;best:=delta*delta;
      for i in 1:3 loop
        start:=if i==1 then a elseif i==2 then b else c;
        edge:=(if i==1 then b elseif i==2 then c else a)-start;
        t:=min(1,max(0,((p-start)*edge)/(edge*edge)));
        candidate:=start+t*edge;delta:=p-candidate;distance:=delta*delta;
        if distance<best then q:=candidate;best:=distance;end if;
      end for;
    end if;
  end closestTriangle;

  function sphereMesh "Contact between a body sphere and a static mesh, resolved in world coordinates"
    input Real originA[3](each unit="m"),centreA[3](each unit="m"),radiusA(unit="m");
    input Real originB[3](each unit="m"),TB[3,3] "World to mesh rotation";
    input TriangleMesh mesh;
    output Collision.ContactPoint point;
  protected
    Real p[3],a[3],b[3],c[3],q[3],delta[3],normal[3],nearest[3],faceNormal[3],n[3];
    Real squared,best,distance;
    Boolean inside;
  algorithm
    p:=TB*((originA-originB)+centreA);
    best:=Modelica.Constants.inf;nearest:=zeros(3);faceNormal:={0,0,1};inside:=mesh.closedConvex;
    for i in 1:mesh.nFaces loop
      a:=mesh.vertices[mesh.faces[i,1],:];b:=mesh.vertices[mesh.faces[i,2],:];c:=mesh.vertices[mesh.faces[i,3],:];
      normal:=cross(b-a,c-a);inside:=inside and (p-a)*normal<=0;
      q:=closestTriangle(p,a,b,c);delta:=p-q;squared:=delta*delta;
      if squared<best then
        best:=squared;nearest:=q;faceNormal:=normal/sqrt(normal*normal);
      end if;
    end for;
    distance:=sqrt(best);
    n:=transpose(TB)*(if distance>1e-12 then (if inside then -1 else 1)*(p-nearest)/distance else faceNormal);
    point:=Collision.ContactPoint(gap=(if inside then -distance else distance)-radiusA,n=n,
      armA=centreA-radiusA*n,armB=transpose(TB)*nearest);
  end sphereMesh;

  model StaticMeshContact "Any number of guard spheres on frame_a against a fixed triangle mesh"
    parameter Integer n(min=1)=1;
    parameter Real centre[n,3](each unit="m")=zeros(n,3),radius[n](each unit="m",each min=0);
    parameter TriangleMesh mesh;
    parameter Real originWorld[3](each unit="m")=zeros(3),worldToMesh[3,3]=identity(3);
    parameter Collision.Material material;
    Interfaces.Frame_a frame_a;
    output Real forceWorld[3](each unit="N"),torqueWorld[3](each unit="N.m");
  protected
    Forces.WorldForceAndTorque wrench(resolveInFrame=Types.ResolveInFrameB.world,animation=false);
    Collision.ContactPoint points[n];
    Real force[n,3],torque[n,3];
  equation
    connect(frame_a,wrench.frame_b);
    for i in 1:n loop
      points[i]=sphereMesh(frame_a.r_0,transpose(frame_a.R.T)*centre[i,:],radius[i],originWorld,worldToMesh,mesh);
      force[i,:]=Collision.contactForce(points[i],transpose(frame_a.R.T)*frame_a.v+cross(transpose(frame_a.R.T)*frame_a.R.w,points[i].armA),material);
      torque[i,:]=cross(points[i].armA,force[i,:]);
    end for;
    for k in 1:3 loop
      forceWorld[k]=sum(force[:,k]);torqueWorld[k]=sum(torque[:,k]);
    end for;
    wrench.force=forceWorld;wrench.torque=torqueWorld;
  end StaticMeshContact;

  model VisualShapes "Massless visual instances attached to one frame, with individual poses, scales and asset URIs"
    parameter Integer n(min=0)=0;
    parameter String uri[n] "One mesh asset per instance";
    parameter Integer color[n,3](each min=0,each max=255)=fill(155,n,3)
      "Visible RGB per visual instance, in red, green, blue channel order";
    input Real bodyTemperature(unit="K", min=0)=293.15
      "Default surface temperature for shapes on this frame";
    input Real temperature[n](each unit="K", each min=0)=fill(bodyTemperature,n)
      "Surface temperature of each shape; may be bound to a thermal model";
    parameter Real offset[n,3](each unit="m")=zeros(n,3),scale[n,3]=ones(n,3);
    parameter Real bodyToVisual[n,3,3]={identity(3) for i in 1:n};
    Interfaces.Frame_a frame_a;
    output Real positionWorld[n,3](each unit="m"),worldToVisual[n,3,3];
  equation
    frame_a.f=zeros(3);frame_a.t=zeros(3);frame_a.dv=zeros(3);frame_a.pA=zeros(6);frame_a.IA=zeros(21);
    for i in 1:n loop
      positionWorld[i,:]=frame_a.r_0+transpose(frame_a.R.T)*offset[i,:];
      worldToVisual[i,:,:]=bodyToVisual[i,:,:]*frame_a.R.T;
    end for;
  end VisualShapes;
end Geometry;
