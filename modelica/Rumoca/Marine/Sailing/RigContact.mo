within Rumoca.Marine.Sailing;
package RigContact "Three-dimensional compliant contact between two Hobie sailing rigs"
  constant Real clothRadius=.008 "Envelope for each side of a flexible sail, m";

  function appendRig "Add the boom, bow bridles and trampoline frame to the standing rig"
    input Real standing[19,7],gooseneck[3],sailAxes[3,3],elevation,boomLength;
    output Real capsules[28,7];
  protected
    Real boomOffset[3],boomEnd[3];
  algorithm
    capsules:=zeros(28,7);
    capsules[1:19,:]:=standing;
    boomOffset:=sailAxes*{-.029*sin(elevation),0,-.029*cos(elevation)};
    boomEnd:=sailAxes*{-boomLength*cos(elevation),0,boomLength*sin(elevation)};
    capsules[20,:]:=cat(1,gooseneck+boomOffset,gooseneck+boomOffset+boomEnd,{.040});
    capsules[21,:]:={2.520,1.016,.2261,2.29,0,.65,.004};
    capsules[22,:]:={2.520,-1.016,.2261,2.29,0,.65,.004};
    capsules[23,:]:={.4225,1.02,.4265,.4225,-1.02,.4265,.057};
    capsules[24,:]:={-1.40,1.02,.410,-1.40,-1.02,.410,.056};
    // The four elliptical uprights in the baked Hobie trampoline frame.
    capsules[25,:]:={-1.40,1.02,.179452,-1.40,1.02,.387,.052};
    capsules[26,:]:={-1.40,-1.02,.179452,-1.40,-1.02,.387,.052};
    capsules[27,:]:={.405,1.02,.116091,.405,1.02,.387,.052};
    capsules[28,:]:={.405,-1.02,.116091,.405,-1.02,.387,.052};
  end appendRig;

  function sailVertices "Transform the two native cloth meshes into hull axes"
    input Real main[:,3],jib[:,3],axes[2,3,3],reference[2,3];
    output Real vertices[64,3];
  algorithm
    vertices:=zeros(64,3);
    for i in 1:size(main,1) loop
      vertices[i,:]:=reference[1,:]+axes[1,:,:]*main[i,:];
    end for;
    for i in 1:size(jib,1) loop
      vertices[40+i,:]:=reference[2,:]+axes[2,:,:]*jib[i,:];
    end for;
  end sailVertices;

  function panels "The same two triangles per native cloth cell used by the sail renderer"
    input Real vertices[64,3];
    output Real triangles[84,3,3];
  protected
    Integer base,cell;
  algorithm
    triangles:=zeros(84,3,3);
    for band in 0:13 loop
      for chord in 1:3 loop
        base:=4*(band+(if band>=9 then 1 else 0))+chord;
        cell:=6*band+2*(chord-1);
        triangles[cell+1,:,:]:={vertices[base,:],vertices[base+1,:],vertices[base+5,:]};
        triangles[cell+2,:,:]:={vertices[base,:],vertices[base+5,:],vertices[base+4,:]};
      end for;
    end for;
  end panels;

  function bodyRotation
    input Real yaw,heel,pitch;
    output Real axes[3,3];
  algorithm
    axes:=[cos(yaw),-sin(yaw),0;sin(yaw),cos(yaw),0;0,0,1]*
      [cos(pitch),sin(pitch)*sin(heel),sin(pitch)*cos(heel);0,cos(heel),-sin(heel);
       -sin(pitch),cos(pitch)*sin(heel),cos(pitch)*cos(heel)];
  end bodyRotation;

  function angularVelocity
    input Real yaw,pitch,yawRate,rollRate,pitchRate;
    output Real spin[3];
  algorithm
    spin:={cos(yaw)*rollRate*cos(pitch)-sin(yaw)*pitchRate,
      sin(yaw)*rollRate*cos(pitch)+cos(yaw)*pitchRate,yawRate-rollRate*sin(pitch)};
  end angularVelocity;

  function reaction "One compliant force and moment from a surface gap and a shared contact point"
    input Rumoca.Collision.ContactPoint point;
    input Real relativeOrigin[3],velocityA[3],velocityB[3],spinA[3],spinB[3],stepSize;
    input Integer groupA,groupB;
    output Real wrench[6],peak;
  protected
    Real stiffness,damping,friction;
  algorithm
    stiffness:=if groupA>=4 and groupB>=4 then 1150 elseif max(groupA,groupB)>=4 then 3100
      elseif groupA==3 or groupB==3 then 6500 else 14000;
    damping:=if groupA>=4 and groupB>=4 then 45 elseif max(groupA,groupB)>=4 then 100
      elseif groupA==3 or groupB==3 then 150 else 300;
    friction:=if max(groupA,groupB)>=4 then .11 else .23;
    (wrench,peak):=Rumoca.Collision.predictedLinearContact(point,relativeOrigin,velocityA,velocityB,spinA,spinB,stepSize,
      stiffness,damping,friction,.2,.075,.10,.012);
  end reaction;

  function capsuleBounds
    input Real caps[28,7];
    output Real bounds[28,6];
  algorithm
    bounds:=zeros(28,6);
    for i in 1:28 loop
      bounds[i,:]:=Rumoca.Collision.capsuleAabb(caps[i,:]);
    end for;
  end capsuleBounds;

  function triangleBounds
    input Real triangles[84,3,3];
    output Real bounds[84,6],normal[84,3];
  algorithm
    bounds:=zeros(84,6);normal:=zeros(84,3);
    for i in 1:84 loop
      normal[i,:]:=Rumoca.Collision.triangleUnitNormal(triangles[i,:,:]);
      for axis in 1:3 loop
        bounds[i,axis]:=min(triangles[i,:,axis])-clothRadius;
        bounds[i,axis+3]:=max(triangles[i,:,axis])+clothRadius;
      end for;
    end for;
  end triangleBounds;

  function groupOfCapsule
    input Integer capsule;
    output Integer group;
  algorithm
    group:=if capsule==20 then 2 elseif (capsule>=8 and capsule<=13) or (capsule>=21 and capsule<=22) then 3 else 1;
  end groupOfCapsule;

  function pairWrench "One strongest witness per pair of physical parts on the two boats"
    input Real capsA[28,7],capsB[28,7],meshA[84,3,3],meshB[84,3,3];
    input Real relativeOrigin[3],velocityA[3],velocityB[3],spinA[3],spinB[3],stepSize;
    output Real wrench[6],peak;
  protected
    Real boundsA[112,6],boundsB[112,6],sailsA[84,6],sailsB[84,6],normalA[84,3],normalB[84,3];
    Real chosen[5,5,6],scores[5,5],candidate[6],score,sweep;
    Real relativeVelocity[3],centerDifference[3],axis[3],witness[2,3],boundsLeft[6],overallB[6];
    Real centreA[3],centreB[3],radiusA,radiusB;
    Integer groupA,groupB,triangleA,triangleB,groups[112];
    Boolean isCapsuleA,isCapsuleB,validA[112],validB[112];
    Rumoca.Collision.ContactPoint contact;
  algorithm
    (sailsA,normalA):=triangleBounds(meshA);(sailsB,normalB):=triangleBounds(meshB);
    boundsA:=cat(1,capsuleBounds(capsA),sailsA);
    boundsB:=cat(1,capsuleBounds(capsB),sailsB);
    relativeVelocity:=velocityA-velocityB;
    sweep:=min(.10,stepSize*(sqrt(relativeVelocity*relativeVelocity)+8.7*(sqrt(spinA*spinA)+sqrt(spinB*spinB))));
    chosen:=zeros(5,5,6);scores:=zeros(5,5);
    groups:=fill(1,112);validA:=fill(false,112);validB:=fill(false,112);
    overallB:={1e6,1e6,1e6,-1e6,-1e6,-1e6};
    for i in 1:112 loop
      isCapsuleA:=i<=28;triangleA:=max(1,i-28);
      groups[i]:=if isCapsuleA then groupOfCapsule(i) elseif triangleA<=54 then 4 else 5;
      validA[i]:=if isCapsuleA then capsA[i,7]>0 else normalA[triangleA,:]*normalA[triangleA,:]>.5;
      validB[i]:=if isCapsuleA then capsB[i,7]>0 else normalB[triangleA,:]*normalB[triangleA,:]>.5;
      if validB[i] then
        for k in 1:3 loop
          overallB[k]:=min(overallB[k],boundsB[i,k]);
          overallB[k+3]:=max(overallB[k+3],boundsB[i,k+3]);
        end for;
      end if;
    end for;
    for i in 1:112 loop
      if validA[i] then
        boundsLeft:=boundsA[i,:]+{-sweep,-sweep,-sweep,sweep,sweep,sweep};
        if Rumoca.Collision.aabbOverlap(boundsLeft[1:3],boundsLeft[4:6],overallB[1:3],overallB[4:6]) then
          isCapsuleA:=i<=28;triangleA:=max(1,i-28);groupA:=groups[i];
          for j in 1:112 loop
            if validB[j] and boundsLeft[1]<=boundsB[j,4] and boundsLeft[4]>=boundsB[j,1]
              and boundsLeft[2]<=boundsB[j,5] and boundsLeft[5]>=boundsB[j,2]
              and boundsLeft[3]<=boundsB[j,6] and boundsLeft[6]>=boundsB[j,3] then
              isCapsuleB:=j<=28;triangleB:=max(1,j-28);groupB:=groups[j];
              centreA:=if isCapsuleA then (capsA[i,1:3]+capsA[i,4:6])/2
                else (meshA[triangleA,1,:]+meshA[triangleA,2,:]+meshA[triangleA,3,:])/3;
              centreB:=if isCapsuleB then (capsB[j,1:3]+capsB[j,4:6])/2
                else (meshB[triangleB,1,:]+meshB[triangleB,2,:]+meshB[triangleB,3,:])/3;
              centerDifference:=centreA-centreB;
              if isCapsuleA and isCapsuleB then
                contact:=Rumoca.Collision.capsuleEndpoints(capsA[i,:],capsB[j,:]);
                if abs(contact.gap+capsA[i,7]+capsB[j,7])<1e-8 then
                  axis:=Rumoca.Collision.coincidentContactNormal(contact.n,centerDifference,-relativeOrigin,relativeVelocity);
                  centreA:=contact.armA+capsA[i,7]*contact.n;
                  centreB:=contact.armB-capsB[j,7]*contact.n;
                  contact:=Rumoca.Collision.ContactPoint(contact.gap,axis,centreA-capsA[i,7]*axis,centreB+capsB[j,7]*axis);
                end if;
              else
                radiusA:=if isCapsuleA then capsA[i,7] else clothRadius;
                radiusB:=if isCapsuleB then capsB[j,7] else clothRadius;
                if isCapsuleA then
                  axis:=normalB[triangleB,:];
                  witness:=Rumoca.Collision.closestSegmentTriangle(capsA[i,1:3],capsA[i,4:6],meshB[triangleB,:,:],axis);
                elseif isCapsuleB then
                  axis:=normalA[triangleA,:];
                  witness:=Rumoca.Collision.closestSegmentTriangle(capsB[j,1:3],capsB[j,4:6],meshA[triangleA,:,:],axis);
                  witness:={witness[2,:],witness[1,:]};
                else
                  axis:=Rumoca.Collision.canonicalAxis(normalA[triangleA,:])+Rumoca.Collision.canonicalAxis(normalB[triangleB,:]);
                  witness:=Rumoca.Collision.closestTriangleTriangle(meshA[triangleA,:,:],meshB[triangleB,:,:],normalA[triangleA,:],normalB[triangleB,:]);
                end if;
                contact:=Rumoca.Collision.roundedWitnessContact(witness,radiusA,radiusB,axis,centerDifference,-relativeOrigin,relativeVelocity);
              end if;
              if contact.gap<sweep+1e-8 then
                (candidate,score):=reaction(contact,relativeOrigin,velocityA,velocityB,spinA,spinB,stepSize,groupA,groupB);
                if score>scores[groupA,groupB] then
                  scores[groupA,groupB]:=score;chosen[groupA,groupB,:]:=candidate;
                end if;
              end if;
            end if;
          end for;
        end if;
      end if;
    end for;
    wrench:=zeros(6);peak:=0;
    for a in 1:5 loop
      for b in 1:5 loop
        wrench:=wrench+chosen[a,b,:];peak:=max(peak,scores[a,b]);
      end for;
    end for;
  end pairWrench;

  function shapeAgainstPontoon "Rounded segment or sail triangle against the fitted triangular hull shell"
    input Real shape[3,3],radius,sweep;
    input Boolean cloth;
    output Rumoca.Collision.ContactPoint contact;
  protected
    final parameter Real vertices[96,3]=Shore.pontoonVertices();
    final parameter Integer faces[188,3]=Shore.pontoonFaces();
    Real low[3],high[3],probe[3],hullFace[3,3],hullNormal[3],shapeNormal[3];
    Real gap[4],witness[2,3],delta[3],distance2,nearest2,distance;
    Real faceX[3],margin;
    Integer first,last;
  algorithm
    contact:=Rumoca.Collision.ContactPoint(1e3,{0,0,1},zeros(3),zeros(3));
    margin:=radius+sweep+1e-8;
    low:={min(shape[:,1]),min(shape[:,2]),min(shape[:,3])}-fill(margin,3);
    high:={max(shape[:,1]),max(shape[:,2]),max(shape[:,3])}+fill(margin,3);
    if not Rumoca.Collision.aabbOverlap(low,high,{-2.52,-.185,-.37},{2.52,.185,.231}) then return;end if;
    shapeNormal:=if cloth then Rumoca.Collision.triangleUnitNormal(shape) else zeros(3);
    if cloth and shapeNormal*shapeNormal<.5 then return;end if;
    // Signed samples detect a shape whose axis or cloth is already inside the shell.
    for i in 1:(if cloth then 4 else 3) loop
      probe:=if i<=2 then shape[i,:] elseif i==3 then shape[3,:]
        else (shape[1,:]+shape[2,:]+shape[3,:])/3;
      gap:=Shore.pontoonGap(probe,vertices,margin,faces,true);
      if gap[1]-radius<contact.gap then
        contact:=Rumoca.Collision.ContactPoint(gap[1]-radius,gap[2:4],
          probe-radius*gap[2:4],probe-gap[1]*gap[2:4]);
      end if;
    end for;
    if contact.gap< -radius then return;end if;
    // An edge can cross the shell between every sample. Resolve complete
    // segments and triangle edges against the actual nearby shell faces.
    nearest2:=max(0,min(radius+sweep,contact.gap+radius))^2;
    first:=1;last:=11;
    for ring in 2:11 loop
      if vertices[8*(ring-1)+1,1]<low[1] then first:=ring;end if;
      if vertices[8*(ring-1)+1,1]>high[1] then last:=min(last,ring-1);end if;
    end for;
    for face in 1:188 loop
      // The last twelve triangles close the bow and stern rings.
      if face>176 or (face>16*(first-1) and face<=16*last) then
        faceX:={vertices[faces[face,1],1],vertices[faces[face,2],1],vertices[faces[face,3],1]};
        hullFace:={vertices[faces[face,1],:],vertices[faces[face,2],:],vertices[faces[face,3],:]};
        if Rumoca.Collision.aabbOverlap(low,high,{min(faceX),min(hullFace[:,2]),min(hullFace[:,3])},
           {max(faceX),max(hullFace[:,2]),max(hullFace[:,3])}) then
          hullNormal:=Rumoca.Collision.triangleUnitNormal(hullFace);
          witness:=if cloth then Rumoca.Collision.closestTriangleTriangle(shape,hullFace,shapeNormal,hullNormal)
            else Rumoca.Collision.closestSegmentTriangle(shape[1,:],shape[2,:],hullFace,hullNormal);
          delta:=witness[1,:]-witness[2,:];distance2:=delta*delta;
          if distance2<nearest2 and hullNormal*hullNormal>.5 then
            distance:=sqrt(distance2);nearest2:=distance2;
            if distance>1e-8 and delta*hullNormal>0 then hullNormal:=delta/distance;end if;
            contact:=Rumoca.Collision.ContactPoint(distance-radius,hullNormal,
              witness[1,:]-radius*hullNormal,witness[2,:]);
          end if;
        end if;
      end if;
    end for;
  end shapeAgainstPontoon;

  function rigAgainstHull "Balanced wrench between the moving rig and both fitted pontoons of a peer"
    input Real capsules[28,7],mesh[84,3,3],rigOrigin[3],hullOrigin[3],hullAxes[3,3];
    input Real rigVelocity[3],hullVelocity[3],rigSpin[3],hullSpin[3],stepSize;
    output Real wrench[6],peak;
  protected
    Real relativeOrigin[3],relativeVelocity[3],rigRate,hullRate,sweep,margin,radius,score;
    Real extent[3],hullCentre[3],low[3],high[3],shape[3,3],localShape[3,3],offset[3];
    Real chosen[5,6],scores[5],candidate[6];
    Integer group,triangle;
    Boolean cloth;
    Rumoca.Collision.ContactPoint localContact,contact;
  algorithm
    relativeOrigin:=hullOrigin-rigOrigin;
    relativeVelocity:=rigVelocity-hullVelocity;
    rigRate:=sqrt(rigSpin*rigSpin);hullRate:=sqrt(hullSpin*hullSpin);
    sweep:=min(.10,stepSize*(sqrt(relativeVelocity*relativeVelocity)+8.7*rigRate+2.85*hullRate));
    hullCentre:=hullOrigin+hullAxes*{0,0,-.067};
    extent:=abs(hullAxes)*{2.52,1.205,.304};
    chosen:=zeros(5,6);scores:=zeros(5);localShape:=zeros(3,3);
    for i in 1:112 loop
      cloth:=i>28;triangle:=max(1,i-28);
      radius:=if cloth then clothRadius else capsules[i,7];
      if radius>0 then
        shape:=if cloth then mesh[triangle,:,:] else {capsules[i,1:3],capsules[i,4:6],.5*(capsules[i,1:3]+capsules[i,4:6])};
        margin:=radius+sweep+1e-8;
        low:={min(shape[:,1]),min(shape[:,2]),min(shape[:,3])}-fill(margin,3);
        high:={max(shape[:,1]),max(shape[:,2]),max(shape[:,3])}+fill(margin,3);
        if Rumoca.Collision.aabbOverlap(low,high,hullCentre-extent,hullCentre+extent) then
          group:=if not cloth then groupOfCapsule(i) elseif triangle<=54 then 4 else 5;
          for point in 1:3 loop localShape[point,:]:=transpose(hullAxes)*(shape[point,:]-hullOrigin);end for;
          for pontoon in 1:2 loop
            offset:={0,(3-2*pontoon)*1.02,0};
            localContact:=shapeAgainstPontoon({localShape[1,:]-offset,localShape[2,:]-offset,
              localShape[3,:]-offset},radius,sweep,cloth);
            if localContact.gap<sweep+1e-8 then
              contact:=Rumoca.Collision.ContactPoint(localContact.gap,hullAxes*localContact.n,
                relativeOrigin+hullAxes*(localContact.armA+offset),relativeOrigin+hullAxes*(localContact.armB+offset));
              (candidate,score):=reaction(contact,relativeOrigin,rigVelocity,hullVelocity,rigSpin,hullSpin,stepSize,group,1);
              if score>scores[group] then scores[group]:=score;chosen[group,:]:=candidate;end if;
            end if;
          end for;
        end if;
      end if;
    end for;
    wrench:=zeros(6);peak:=max(scores);
    for groupIndex in 1:5 loop wrench:=wrench+chosen[groupIndex,:];end for;
  end rigAgainstHull;

  function rigLoads
    input Real position[3],axes[3,3],velocity[3],spin[3],localCapsules[28,7],localVertices[64,3],stepSize;
    input Real traffic[:,9],tilt[size(traffic,1),2],rates[size(traffic,1),3];
    input Real capsules[size(traffic,1),28,7],vertices[size(traffic,1),64,3];
    output Real wrench[6] "East, north and up force and moment about the local hull origin";
    output Real contacts[size(traffic,1)];
  protected
    Real localCaps[28,7],peerCaps[28,7],localMesh[84,3,3],peerMesh[84,3,3],posed[64,3];
    Real relativeOrigin[3],peerAxes[3,3],peerVelocity[3],peerSpin[3],reactionWrench[6],peak;
    Real rigToHull[6],hullToRig[6],rigHullPeak,hullRigPeak;
    Boolean prepared;
  algorithm
    wrench:=zeros(6);contacts:=zeros(size(traffic,1));
    localCaps:=zeros(28,7);localMesh:=zeros(84,3,3);prepared:=false;
    for peer in 1:size(traffic,1) loop
      relativeOrigin:={traffic[peer,2]-position[1],traffic[peer,3]-position[2],traffic[peer,8]-position[3]};
      if traffic[peer,1]>.5 and traffic[peer,9]>.5 and traffic[peer,9]<1.5 and capsules[peer,1,7]>0
        and relativeOrigin*relativeOrigin<342.25 then
        if not prepared then
          for i in 1:28 loop
            localCaps[i,:]:=cat(1,axes*localCapsules[i,1:3],axes*localCapsules[i,4:6],{localCapsules[i,7]});
          end for;
          for i in 1:64 loop posed[i,:]:=axes*localVertices[i,:];end for;
          localMesh:=panels(posed);prepared:=true;
        end if;
        peerAxes:=bodyRotation(traffic[peer,4],tilt[peer,1],tilt[peer,2]);
        peerVelocity:={traffic[peer,5],traffic[peer,6],rates[peer,1]};
        peerSpin:=angularVelocity(traffic[peer,4],tilt[peer,2],traffic[peer,7],rates[peer,2],rates[peer,3]);
        for i in 1:28 loop
          peerCaps[i,:]:=cat(1,relativeOrigin+peerAxes*capsules[peer,i,1:3],
            relativeOrigin+peerAxes*capsules[peer,i,4:6],{capsules[peer,i,7]});
        end for;
        for i in 1:64 loop posed[i,:]:=relativeOrigin+peerAxes*vertices[peer,i,:];end for;
        peerMesh:=panels(posed);
        (reactionWrench,peak):=pairWrench(localCaps,peerCaps,localMesh,peerMesh,relativeOrigin,velocity,peerVelocity,spin,peerSpin,stepSize);
        (rigToHull,rigHullPeak):=rigAgainstHull(localCaps,localMesh,zeros(3),relativeOrigin,peerAxes,
          velocity,peerVelocity,spin,peerSpin,stepSize);
        (hullToRig,hullRigPeak):=rigAgainstHull(peerCaps,peerMesh,relativeOrigin,zeros(3),axes,
          peerVelocity,velocity,peerSpin,spin,stepSize);
        wrench:=wrench+reactionWrench+rigToHull-hullToRig-cat(1,zeros(3),cross(relativeOrigin,hullToRig[1:3]));
        contacts[peer]:=max(peak,max(rigHullPeak,hullRigPeak));
      end if;
    end for;
  end rigLoads;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Marine.Sailing.RigContact.rigLoads\">rigLoads</a> combines
sail panels and capsule geometry to compute contact with neighbouring rigs. Each side
of the flexible sail has an 8 mm envelope. The six returned loads are force and moment
about the local hull origin, resolved east, north and up. The contact array retains
one entry per neighbour.</p>
</html>"));
end RigContact;
