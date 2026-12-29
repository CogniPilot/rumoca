within RumPakStd.Entities.Rdd2;
model Rdd2Survey "CogniPilot RDD2 hovering over the wreck survey area"
  extends Rumoca.Simulation.Robotics.Body;
  import dronePartCount = RumPakStd.Entities.Rdd2.Airframe.partCount;
  model LaunchAircraft "Release a carried airframe into unconstrained rigid-body flight"
    // The start state reaches the protected dynamics through this extends clause, the one
    // place Modelica allows a modifier on a protected element.
    extends RumPakStd.Entities.Rdd2.Plant(dynamics(q_start=startQuaternion,
      v_b_start=startBodyVelocity,omega_start=startBodyRate));
    parameter Real startQuaternion[4]={1,0,0,0} "Initial attitude, body FLU to ENU, w,x,y,z";
    parameter Real startBodyVelocity[3]=zeros(3) "Initial body velocity [m/s]";
    parameter Real startBodyRate[3]=zeros(3) "Initial body angular velocity [rad/s]";
    input Boolean release;
    input Real releasePosition[3],releaseVelocity[3],releaseQuaternion[4],releaseRate[3];
  equation
    when release then
      reinit(dynamics.p,releasePosition);
      reinit(dynamics.v_b,releaseVelocity);
      reinit(dynamics.q,releaseQuaternion);
      reinit(dynamics.omega,releaseRate);
    end when;
  end LaunchAircraft;
  input Real windENU[3] "Wind velocity at the aircraft [m/s]";
  input Real rotorWakeTraffic[4,12]=zeros(4,12)
    "Source type (0 empty, 1 measured rotors, 2 scripted patrol), ENU position, WXYZ quaternion, four speeds [rad/s]";
  parameter Real propellerRadius=Airframe.bladeRadius "Effective RDD2 rotor disk radius [m]";
  parameter Real washThrustSensitivity=.035 "Fractional thrust loss per m/s of incident axial wash";
  output Real rotorWakeWind[3] "Added air velocity at the vehicle center [m/s]";
  output Real rotorWakeWrench[6] "Rotor thrust correction, then moment, in ENU [N, N.m]";
  function rotorWake "Momentum-based Gaussian rotor jets sampled at the frame and each receiving rotor"
    input Real position[3],orientation[4],omega[4],wind[3],sources[4,12],hub[4,3];
    input Real thrustCoefficient,hoverOmega,maxOmega,radius,thrustSensitivity;
    output Real centerWind[3],wrench[6];
  protected
    constant Real airDensity=1.225;
    Real receiveRotation[3,3],sourceRotation[3,3],arm[4,3],point[5,3],wakeVelocity[5,3];
    Real up[3],down[3],drift[3],center[3],relative[3],radial[3],force[3];
    Real induced[4],sourcePower[5], axial,radial2,width,peak,onset,loss,maxInduced;
    Boolean receiving;
  algorithm
    centerWind:=zeros(3);
    wrench:=zeros(6);
    receiving:=false;
    for i in 1:4 loop
      relative:=position-sources[i,2:4];
      receiving:=receiving or (sources[i,1]>.5 and relative*relative<144);
    end for;
    if receiving then
      receiveRotation:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(orientation));
      up:=receiveRotation[:,3];
      point[1,:]:=position;
      for j in 1:4 loop
        arm[j,:]:=receiveRotation*hub[j,:];
        point[j+1,:]:=position+arm[j,:];
      end for;
      wakeVelocity:=zeros(5,3);
      for i in 1:4 loop
        relative:=position-sources[i,2:4];
        if sources[i,1]>.5 and relative*relative<144 then
          for k in 1:4 loop
            // Actuator-disk induced velocity at the source rotor.
            induced[k]:=sqrt(thrustCoefficient/(2*airDensity*Modelica.Constants.pi*radius^2))*
              (if sources[i,1]>1.5 then hoverOmega else min(maxOmega,max(0,sources[i,k+8])));
          end for;
          maxInduced:=max(induced);
          if maxInduced>.01 then
            sourceRotation:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(sources[i,5:8]));
            down:=-sourceRotation[:,3];
            drift:=wind-(wind*down)*down;
            drift:=drift/max(2*maxInduced,sqrt(drift*drift));
            sourcePower:=zeros(5);
            for k in 1:4 loop
              center:=sources[i,2:4]+sourceRotation*hub[k,:];
              for j in 1:5 loop
                relative:=point[j,:]-center;
                axial:=relative*down;
                if axial>0 and axial<12 then
                  radial:=relative-axial*(down+drift);
                  radial2:=radial*radial;
                  width:=.72*radius+.20*axial;
                  if radial2<20*width^2 then
                    // The integral of rho*V^2 over a circular Gaussian jet is
                    // rho*pi*width^2*peak^2. Rotor momentum adds where jets overlap.
                    peak:=sqrt(2)*induced[k]*radius/width;
                    onset:=min(1,axial/radius);
                    sourcePower[j]:=sourcePower[j]+peak^2*exp(-radial2/width^2)*
                      (onset^2*(3-2*onset))^2*(1-(axial/12)^2)^2;
                  end if;
                end if;
              end for;
            end for;
            for j in 1:5 loop
              wakeVelocity[j,:]:=wakeVelocity[j,:]+sqrt(sourcePower[j])*down;
            end for;
          end if;
        end if;
      end for;
      centerWind:=wakeVelocity[1,:];
      for j in 1:4 loop
        // First-order change in thrust coefficient with axial inflow at fixed RPM.
        loss:=thrustCoefficient*omega[j]^2*min(.75,thrustSensitivity*max(0,-(wakeVelocity[j+1,:]*up)));
        force:=-loss*up;
        wrench[1:3]:=wrench[1:3]+force;
        wrench[4:6]:=wrench[4:6]+cross(arm[j,:],force);
      end for;
    end if;
  end rotorWake;
  parameter Real bedHeight=-13.71, displacedVolume=0 "Flooded vehicle displacement [m3]";
  parameter Real waterDragArea=.075,bodyHeight=.16;
  input Real motorCut,waterLevel,currentENU[3];
  output Real immersed;
  input Real droneTraffic[4,14]=zeros(4,14) "Active, ENU position, WXYZ quaternion, ENU linear and angular velocity";
  discrete output Real droneContactWrench[6](each start=0,each fixed=true) "Drone contact force and moment in ENU";

  input Real deckEnabled,deckState[12];
  parameter Boolean carrierLaunch=false "Initialize on the committee launch";
  parameter Boolean islandLaunch=false "Initialize on the island helipad";
  parameter Real islandPad[3]={36,34,Rumoca.Marine.Sailing.Shore.sandHeightUpperBound(36,34,1.5)+.05};
  parameter Real airborneStartAltitude=5 "Free-flight starting altitude in ENU metres";
  parameter Real airborneStartQuaternion[4]={1,0,0,0} "Free-flight starting body orientation, WXYZ";
  parameter Real airborneStartVelocity[3]=zeros(3) "Free-flight starting velocity in ENU m/s";
  parameter Real airborneStartAngularVelocity[3]=zeros(3) "Free-flight starting angular velocity in ENU rad/s";
  final parameter Real initialAltitude=if islandLaunch then islandPad[3]+Airframe.skidDrop else airborneStartAltitude;
  final parameter Real initialRotation[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(airborneStartQuaternion);
  constant Real spoolDuration(unit="s")=.075 "Six motor spin-up time constants";
  output Real onCarrier=if noEvent(spoolTime>=0 and spoolTime<spoolDuration) then 1.0 else 0.0;
  final parameter Real padRest[3]=Rumoca.Marine.Sailing.Shore.committeePadCenter+{0,0,-min(droneContactParts[6:9,:,3])};
  input Real sailDeckEnabled,sailDeckState[12],isCatamaran;
  input Real vesselDecks[4,14]=zeros(4,14) "Active, surface kind, ENU deck pose and twist";
  input Real autoLand=0,landingCue[6]=zeros(6) "Visual lock, east/north offset, height above pad, east/north pad velocity";
  input Real landingRange[2]=zeros(2) "Valid solid laser return and body height above the return [m]";
  output Integer landingState "0 manual, 1 searching, 2 aligning, 3 descending, 4 landed";
  output Real vesselDeckWrenches[4,12] "Contact on aircraft then each vessel, in ENU";
  discrete output Real terrainWrench[6](each start=0,each fixed=true)
    "Sampled static island contact on aircraft, including terrain, boardwalk and trees, in ENU";
  input Real movingPanels[2,13]=zeros(2,13),panelSpeed=0;
  input Real islandStructures[320,13]=zeros(320,13)
    "Four upper corners in box order, then the downward thickness of each world solid";
  input Real islandTrunks[40,7]=zeros(40,7)
    "World-space capsule endpoints and radius for each palm trunk section";
  output Real sailWrench[12] "Contact on aircraft then sailboat in ENU";
  output Real deckWrench[12] "World force and torque on drone then launch";
  final parameter Real droneContactParts[dronePartCount,8,3]=Airframe.contactParts(aircraft.rotorGeometry.positionBodyFlu_m,propellerRadius);
  final parameter Real droneContactRadius=sqrt(max({sum(droneContactParts[part,i,:].^2) for part in 1:dronePartCount, i in 1:8}));
  final parameter Real droneContactLower[3]={min(droneContactParts[:,:,axis]) for axis in 1:3};
  final parameter Real droneContactUpper[3]={max(droneContactParts[:,:,axis]) for axis in 1:3};
  final parameter Integer droneContactFaces[12,3]=Rumoca.Marine.Sailing.Shore.boxFaces();

  import Geometry = .Rumoca.Collision;

  function droneMeshContacts "Compliant contact forces and moments from nearby RDD2 mesh components"
    input Real traffic[4,14],position[3],quaternion[4],velocity[3],bodyRate[3],parts[dronePartCount,8,3],radius;
    input Integer faces[12,3];
    output Real wrench[6];
  protected
    Real ownRotation[3,3],peerRotation[3,3],relative[3],partA[dronePartCount,8,3],partB[dronePartCount,8,3],boundsA[dronePartCount,2,3],boundsB[dronePartCount,2,3];
    Real candidate[4],gap,normal[3],contact[3],force[3],moment[3],reaction[3],reactionMoment[3];
    Integer partI,partJ;
    Boolean ready;
    Geometry.ContactPoint point;
    Geometry.Material material(k=2000,d=.55,mu=.32,eps=.0003,v_eps=.08);
  algorithm
    wrench:=zeros(6);
    ready:=false;
    for peer in 1:4 loop
      relative:=traffic[peer,2:4]-position;
      ready:=ready or (traffic[peer,1]>.5 and relative*relative<(2*radius)^2);
    end for;
    if not ready then return; end if;
    ownRotation:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quaternion));
    partA:=zeros(dronePartCount,8,3);
    boundsA:=zeros(dronePartCount,2,3);
    for i in 1:dronePartCount loop
      for j in 1:8 loop
        partA[i,j,:]:=ownRotation*parts[i,j,:];
      end for;
      for k in 1:3 loop
        boundsA[i,1,k]:=min(partA[i,:,k]);
        boundsA[i,2,k]:=max(partA[i,:,k]);
      end for;
    end for;
    for peer in 1:4 loop
      relative:=traffic[peer,2:4]-position;
      if traffic[peer,1]>.5 and relative*relative<(2*radius)^2 then
        peerRotation:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(traffic[peer,5:8]));
        partB:=zeros(dronePartCount,8,3);
        boundsB:=zeros(dronePartCount,2,3);
        for i in 1:dronePartCount loop
          for j in 1:8 loop
            partB[i,j,:]:=relative+peerRotation*parts[i,j,:];
          end for;
          for k in 1:3 loop
            boundsB[i,1,k]:=min(partB[i,:,k]);
            boundsB[i,2,k]:=max(partB[i,:,k]);
          end for;
        end for;
        gap:=0;
        normal:=zeros(3);
        partI:=1;
        partJ:=1;
        for i in 1:dronePartCount loop
          for j in 1:dronePartCount loop
          if Geometry.aabbOverlap(boundsA[i,1,:],boundsA[i,2,:],boundsB[j,1,:],boundsB[j,2,:]) then
              candidate:=Geometry.hexahedronGap(partA[i,:,:],partB[j,:,:],faces);
              if candidate[1]<gap then
                gap:=candidate[1];
                normal:=candidate[2:4];
                partI:=i;
                partJ:=j;
              end if;
            end if;
          end for;
        end for;
        if gap<0 then
          // The strongest contact per airframe pair avoids counting overlapping
          // mounting pieces as extra stiffness.
          contact:=.5*(Geometry.meanSupportPoint(partA[partI,:,:],-normal)+Geometry.meanSupportPoint(partB[partJ,:,:],normal));
          gap:=max(-.065,gap);
          point:=Geometry.ContactPoint(gap,normal,contact+.5*gap*normal,contact-relative-.5*gap*normal);
          (force,moment,reaction,reactionMoment):=Geometry.pairWrenches(point,velocity,ownRotation*bodyRate,
            traffic[peer,9:11],traffic[peer,12:14],material);
          wrench:=wrench+cat(1,force,moment);
        end if;
      end if;
    end for;
  end droneMeshContacts;

  function pointBoxGap "Exact signed gap to the faces of a triangulated box"
    input Real p[3],lo[3],hi[3];
    output Real gap[4];
  protected
    Geometry.ContactPoint hit;
  algorithm
    hit:=Geometry.sphereBox(p,zeros(3),0,(lo+hi)/2,zeros(3),identity(3),(hi-lo)/2);
    gap:=cat(1,{hit.gap},hit.n);
  end pointBoxGap;

  function worldHull "Transforms each airframe hull and computes broad-phase bounds"
    input Real rotation[3,3],parts[dronePartCount,8,3];
    output Real vertices[dronePartCount,8,3],lo[dronePartCount,3],hi[dronePartCount,3],sceneLo[3],sceneHi[3];
  algorithm
    vertices:=zeros(dronePartCount,8,3);lo:=zeros(dronePartCount,3);hi:=zeros(dronePartCount,3);
    for part in 1:dronePartCount loop
      for i in 1:8 loop
        vertices[part,i,:]:=rotation*parts[part,i,:];
      end for;
      for k in 1:3 loop
        lo[part,k]:=min(vertices[part,:,k]);hi[part,k]:=max(vertices[part,:,k]);
      end for;
    end for;
    sceneLo:={min(lo[:,k]) for k in 1:3};sceneHi:={max(hi[:,k]) for k in 1:3};
  end worldHull;

  function terrainContact "Support of the aircraft's convex hulls over the island sand and rocks"
    input Real p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3];
    input Real radius,lower[3],upper[3];
    output Real wrench[6];
  protected
    Real A[3,3],w[3],r[3],site[3],contact[5],lowest,upperSurface,loadedVertices,partWrench[6],vertices[dronePartCount,8,3];
    Boolean candidates[46];
  algorithm
    wrench:=zeros(6);
    A:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quat));
    lowest:=p[3]+Geometry.boundsProjectionMin(lower,upper,A[3,:]);
    if Rumoca.Marine.Sailing.Shore.clearOfShore(p[1],p[2],lowest,radius) then return;end if;
    w:=A*bodyRate;
    vertices:=worldHull(A,parts);
    (candidates,upperSurface):=Rumoca.Marine.Sailing.Shore.rockCandidates(p,radius);
    upperSurface:=max(upperSurface,Rumoca.Marine.Sailing.Shore.sandHeightUpperBound(p[1],p[2],radius));
    for part in 1:dronePartCount loop
      loadedVertices:=0;partWrench:=zeros(6);
      // A ridge can support the top or bottom face of the fuselage
      // without reaching its corners.
      if part==1 then
        for face in 0:1 loop
          r:=.25*(vertices[part,4*face+1,:]+vertices[part,4*face+2,:]+vertices[part,4*face+3,:]+vertices[part,4*face+4,:]);
          if p[3]+r[3]<=upperSurface then
            contact:=Rumoca.Marine.Sailing.Shore.skinContact(p+r,1,0,v+cross(w,r),23,candidates=candidates);
            loadedVertices:=loadedVertices+Rumoca.Marine.Sailing.Shore.smoothStep(-contact[5]/.003);
            partWrench:=partWrench+cat(1,contact[1:3],cross(r,contact[1:3]));
          end if;
        end for;
      end if;
      for i in 1:8 loop
        r:=vertices[part,i,:];
        site:=p+r;
        if site[3]<=upperSurface then
          contact:=Rumoca.Marine.Sailing.Shore.skinContact(site,1,0,v+cross(w,r),23,candidates=candidates);
          loadedVertices:=loadedVertices+Rumoca.Marine.Sailing.Shore.smoothStep(-contact[5]/.003);
          partWrench:=partWrench+cat(1,contact[1:3],cross(r,contact[1:3]));
        end if;
      end for;
      // Vertices on one convex hull distribute a load. Separate hulls
      // each support the airframe when they contact the terrain.
      wrench:=wrench+partWrench/max(1,loadedVertices);
    end for;
  end terrainContact;

  function shapeLoads "Apply the deepest load for each convex airframe hull"
    input Real v[3],w[3],best[dronePartCount,7];
    input Real relativeOrigin[3]=zeros(3),surfaceVelocity[3]=zeros(3),surfaceSpin[3]=zeros(3);
    output Real wrench[6];
  protected
    Real arm[3];
    Geometry.ContactPoint hit;
  algorithm
    wrench:=zeros(6);
    for part in 1:dronePartCount loop
      if best[part,1]<.012 and best[part,2:4]*best[part,2:4]>.5 then
        arm:=best[part,5:7];
        hit:=Geometry.ContactPoint(best[part,1],best[part,2:4],arm,arm);
        // Use the linear, capped penetration law for loads held over a 10 ms
        // step. Its damping is in N.s/m and does not multiply the spring load.
        wrench:=wrench+Geometry.predictedLinearContact(hit,relativeOrigin,v,surfaceVelocity,w,surfaceSpin,
          .01,900,4,.55,.08,.06,.012,.015);
      end if;
    end for;
  end shapeLoads;

  function structureContact "Convex solid contact against boardwalk decks and posts"
    input Real p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3];
    input Real structures[:,13];
    input Integer faces[12,3];
    output Real wrench[6];
  protected
    Real A[3,3],w[3],vertices[dronePartCount,8,3],lo[dronePartCount,3],hi[dronePartCount,3],sceneLo[3],sceneHi[3];
    Real top[4,3],obstacle[8,3],obstacleLo[3],obstacleHi[3],gap[4],best[dronePartCount,7],arm[3];
    Real actual[8,3],plane[3],topPlane,bottomPlane,depth,padding,n[3];
    Boolean plank;
  algorithm
    A:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quat));
    w:=A*bodyRate;
    (vertices,lo,hi,sceneLo,sceneHi):=worldHull(A,parts);
    best:=zeros(dronePartCount,7);top:=zeros(4,3);
    for part in 1:dronePartCount loop
      best[part,1]:=.012;
    end for;
    for j in 1:size(structures,1) loop
      if structures[j,13]>0 and abs(structures[j,1]-p[1])<12 and abs(structures[j,2]-p[2])<10 then
        depth:=structures[j,13];
        plank:=depth<=.06;
        padding:=if plank then .018 else 0;
        for i in 1:4 loop
          top[i,:]:={structures[j,3*i-2],structures[j,3*i-1],structures[j,3*i]}-p;
        end for;
        actual:=cat(1,top,top);
        for i in 1:4 loop
          actual[i,3]:=top[i,3]-depth;
        end for;
        obstacle:=actual;
        for i in 1:4 loop
          obstacle[i,3]:=actual[i,3]-padding;
          obstacle[i+4,3]:=actual[i+4,3]+padding;
        end for;
        plane:=cross(top[2,:]-top[1,:],top[3,:]-top[1,:]);
        plane:=plane*(if plane[3]>=0 then 1 else -1)/sqrt(max(1e-16,plane*plane));
        topPlane:=top[1,:]*plane;
        bottomPlane:=topPlane-depth*plane[3];
        obstacleLo:={min(obstacle[:,k]) for k in 1:3};
        obstacleHi:={max(obstacle[:,k]) for k in 1:3};
        if Geometry.aabbOverlap(sceneLo,sceneHi,obstacleLo,obstacleHi) then
          for part in 1:dronePartCount loop
            if Geometry.aabbOverlap(lo[part,:],hi[part,:],obstacleLo,obstacleHi) then
              gap:=Geometry.hexahedronGap(vertices[part,:,:],obstacle,faces);
              if plank and gap[1]<0 then
                if abs(gap[4])>.7 then
                  // The expanded slab finds approaching contacts. Choose
                  // the real face on the aircraft's side of the deck.
                  n:=if topPlane<=0 or (bottomPlane<0 and v*plane<=0) then plane else -plane;
                  gap:=cat(1,{min(vertices[part,:,:]*n)-max(actual*n)},n);
                else
                  gap:=Geometry.hexahedronGap(vertices[part,:,:],actual,faces);
                end if;
              end if;
              if gap[1]<best[part,1] and (gap[1]<0 or (plank and abs(gap[4])>.7)) then
                arm:=Geometry.meanSupportPoint(vertices[part,:,:],-gap[2:4]);
                best[part,:]:=cat(1,gap,arm);
              end if;
            end if;
          end for;
        end if;
      end if;
    end for;
    wrench:=shapeLoads(v,w,best);
  end structureContact;

  function trunkContact "Contact between palm trunk capsules and the airframe's oriented bounds"
    input Real p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3];
    input Real trunks[40,7];
    output Real wrench[6];
  protected
    Real A[3,3],w[3],r[3],vertices[dronePartCount,8,3],lo[dronePartCount,3],hi[dronePartCount,3],sceneLo[3],sceneHi[3],best[dronePartCount,7];
    Real a[3],b[3],axis[3],length,treeRadius,axes[3,3],obstacleLo[3],obstacleHi[3],boxLo[3],boxHi[3],projected[8,3];
    Geometry.ContactPoint hit;
  algorithm
    A:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quat));
    w:=A*bodyRate;
    (vertices,lo,hi,sceneLo,sceneHi):=worldHull(A,parts);
    best:=zeros(dronePartCount,7);axes:=identity(3);
    for j in 1:size(trunks,1) loop
      treeRadius:=trunks[j,7];
      if treeRadius>0 then
        a:=trunks[j,1:3]-p;b:=trunks[j,4:6]-p;
        obstacleLo:={min(a[k],b[k])-treeRadius for k in 1:3};
        obstacleHi:={max(a[k],b[k])+treeRadius for k in 1:3};
        if Geometry.aabbOverlap(sceneLo,sceneHi,obstacleLo,obstacleHi) then
          axis:=b-a;length:=sqrt(axis*axis);
          axis:=axis/max(1e-12,length);
          for part in 1:dronePartCount loop
            if Geometry.aabbOverlap(lo[part,:],hi[part,:],obstacleLo,obstacleHi) then
              axes[3,:]:=A[:,3];
              r:=vertices[part,2,:]-vertices[part,1,:];
              r:=r-(r*axes[3,:])*axes[3,:];
              axes[1,:]:=r/sqrt(r*r);
              axes[2,:]:=cross(axes[3,:],axes[1,:]);
              projected:=vertices[part,:,:]*transpose(axes);
              boxLo:={min(projected[:,k]) for k in 1:3};
              boxHi:={max(projected[:,k]) for k in 1:3};
              hit:=Geometry.flipped(Geometry.capsuleBox(zeros(3),(a+b)/2,axis,length/2,treeRadius,
                zeros(3),transpose(axes)*((boxLo+boxHi)/2),axes,(boxHi-boxLo)/2));
              if hit.gap<best[part,1] then best[part,:]:=cat(1,{hit.gap},hit.n,hit.armA);end if;
            end if;
          end for;
        end if;
      end if;
    end for;
    wrench:=shapeLoads(v,w,best);
  end trunkContact;

  function cruiserDeckGap "Contact with walkable surfaces of the modeled cabin cruiser"
    input Real site[3],center[3];
    output Real gap[4];
  protected
    // Roof, windshield, foredeck, cockpit sole, engine hatch and swim platform.
    // Each panel gives z at x=0, dz/dx, its x limits and half-beam at each end.
    constant Real panels[7,6]=[2.207,0,-1.24,.82,.98,.93;2.51,-.728,1.19,1.83,.85,.65;
      .902,.117,1.18,2.93,1.02,.58;.824,.137,2.93,3.80,.58,.012;
      .535,0,-3.68,1.12,1.045,1.14;.571,0,-2.645,-1.615,.375,.375;
      .185,0,-4.16,-3.65,.93,1.05];
    Real x,w,h,d,slope;
  algorithm
    x:=site[1];gap:={1,0,0,1};
    for panel in 1:7 loop
      if x>=panels[panel,3] and x<=panels[panel,4] then
        w:=panels[panel,5]+(panels[panel,6]-panels[panel,5])*(x-panels[panel,3])/(panels[panel,4]-panels[panel,3]);
        slope:=panels[panel,2];h:=panels[panel,1]+slope*x;
        if abs(site[2])<=w and center[3]>h and site[3]>h-.34 then
          d:=sqrt(1+slope^2);
          if (site[3]-h)/d<gap[1] then
            gap:={(site[3]-h)/d,-slope/d,0,1/d};
          end if;
        end if;
      end if;
    end for;
  end cruiserDeckGap;

  function committeeObstacleContact "Convex contact against the launch fittings and wind flag"
    input Real frame[3,3],airframe[3,3],center[3],v[3],w[3],deck[12],parts[dronePartCount,8,3],flagYaw;
    output Real result[6];
  protected
    final parameter Integer n=Rumoca.Marine.Sailing.Shore.committeeFittingCount;
    final parameter Real fittings[n,8,3]=Rumoca.Marine.Sailing.Shore.committeeFittings();
    final parameter Integer faces[12,3]=Rumoca.Marine.Sailing.Shore.boxFaces();
    Real obstacle[8,3],vertices[8,3],bounds[2,3],body[3,3],gap[4],best[4],normal[3],contact[3],arm[3];
    Real flagFrame[3,3],origin[3],lower[3],upper[3];
    Boolean nearby[n+1];
    Geometry.ContactPoint pt;
  algorithm
    result:=zeros(6);
    for obstacleIndex in 1:n loop
      nearby[obstacleIndex]:=Geometry.aabbOverlap(center-fill(.36,3),center+fill(.36,3),
        fittings[obstacleIndex,1,:],fittings[obstacleIndex,8,:]);
    end for;
    // The landing gear uses the roof's analytic box contact below.
    nearby[2]:=false;
    nearby[n+1]:=abs(center[3]-3.60)<.76 and (center[1]-Rumoca.Marine.Sailing.Shore.committeeMastX)^2+center[2]^2<1.35^2;
    if not Modelica.Math.BooleanVectors.anyTrue(nearby) then return; end if;
    body:=frame*airframe;
    flagFrame:=[cos(flagYaw),-sin(flagYaw),0;sin(flagYaw),cos(flagYaw),0;0,0,1];
    for obstacleIndex in 1:n+1 loop
      if nearby[obstacleIndex] then
        if obstacleIndex<=n then
          obstacle:=fittings[obstacleIndex,:,:];
        else
          obstacle:=Rumoca.Marine.Sailing.Shore.boxVertices({.49,0,3.60},{.49,.06,.38});
          for i in 1:8 loop
            obstacle[i,:]:={Rumoca.Marine.Sailing.Shore.committeeMastX,0,0}+flagFrame*obstacle[i,:];
          end for;
        end if;
        for axis in 1:3 loop
          lower[axis]:=min(obstacle[:,axis]);upper[axis]:=max(obstacle[:,axis]);
        end for;
        best:=zeros(4);origin:=zeros(3);
        for part in 1:dronePartCount loop
          for i in 1:8 loop
            vertices[i,:]:=center+body*parts[part,i,:];
          end for;
          for axis in 1:3 loop
            bounds[1,axis]:=min(vertices[:,axis]);bounds[2,axis]:=max(vertices[:,axis]);
          end for;
          if Geometry.aabbOverlap(bounds[1,:],bounds[2,:],lower,upper) then
            gap:=Geometry.hexahedronGap(vertices,obstacle,faces);
            if gap[1]<best[1] then
              best:=gap;
              origin:=.5*(Geometry.meanSupportPoint(vertices,-gap[2:4])+Geometry.meanSupportPoint(obstacle,gap[2:4]));
            end if;
          end if;
        end for;
        if best[1]<0 then
          normal:=transpose(frame)*best[2:4];contact:=transpose(frame)*origin;
          arm:=contact-transpose(frame)*center;
          pt:=Geometry.ContactPoint(best[1],normal,arm,arm);
          result:=result+Geometry.predictedLinearContact(pt,-transpose(frame)*center,v,deck[7:9],w,deck[10:12],
            .01,if obstacleIndex<=n then 2400 else 260,if obstacleIndex<=n then 7 else 5,
            if obstacleIndex<=n then .45 else .22,.08,.06,.012,.015);
        end if;
      end if;
    end for;
  end committeeObstacleContact;

  function committeeHullGap "Use the deck plane inside a panel and the closed mesh at the sides"
    input Real site[3];
    output Real gap[4];
  protected
    final parameter Real launch[42,3]=Rumoca.Marine.Sailing.Shore.committeeVertices();
    final parameter Integer launchFaces[80,3]=Rumoca.Marine.Sailing.Shore.committeeFaces();
    Real dx,slope,top,width,d;
  algorithm
    gap:={1,0,0,1};
    // The first vertex of each seven-vertex station is on the sheer.
    for i in 1:7:29 loop
      if site[1]>=launch[i,1] and site[1]<=launch[i+7,1] then
        dx:=launch[i+7,1]-launch[i,1];
        slope:=(launch[i+7,3]-launch[i,3])/dx;
        top:=launch[i,3]+slope*(site[1]-launch[i,1]);
        width:=launch[i,2]+(launch[i+7,2]-launch[i,2])*(site[1]-launch[i,1])/dx;
        if site[3]>top+.013 then
          gap:={1,0,0,1};
          return;
        elseif abs(site[2])<width-.12 and site[1]>launch[1,1]+.12 and site[3]>top-.06 then
          d:=sqrt(1+slope^2);
          gap:={(site[3]-top)/d,-slope/d,0,1/d};
          return;
        end if;
      end if;
    end for;
    gap:=Rumoca.Marine.Sailing.Shore.committeeGap(site,launch,.012,launchFaces);
  end committeeHullGap;

  function committeeMeshContact "Sample hull and fitting impacts separately from continuous pad support"
    input Real B[3,3],deck[12],p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3],wind[2];
    output Real result[12];
  protected
    Real A[3,3],delta[3],center[3],w[3],r[3],normal[3],gap[4],best[dronePartCount,7],load[6];
  algorithm
    result:=zeros(12);
    delta:=p-deck[1:3];
    center:=B*delta;
    if delta*delta>=21 or center[3]>=4.35 or center[3]<=-.6 or abs(center[2])>=1.55 then return; end if;
    A:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quat));
    w:=A*bodyRate;
    load:=committeeObstacleContact(B,A,center,v,w,deck,parts,atan2(wind[2],wind[1])-deck[4]);
    if center[3]<=1.409 then
      best:=zeros(dronePartCount,7);
      for part in 1:dronePartCount loop
        best[part,1]:=.012;
        for i in 1:8 loop
          r:=A*parts[part,i,:];
          gap:=committeeHullGap(center+B*r);
          if gap[1]<best[part,1] then
            normal:=transpose(B)*gap[2:4];
            best[part,:]:=cat(1,{gap[1]},normal,r-.5*gap[1]*normal);
          end if;
        end for;
      end for;
      load:=load+shapeLoads(v,w,best,-delta,deck[7:9],deck[10:12]);
    end if;
    // Shift the opposite moment from the drone origin to the boat origin.
    result:=cat(1,load,-load[1:3],-load[4:6]-cross(delta,load[1:3]));
  end committeeMeshContact;

  function landingContact "Vertex-to-face contact from the drone's convex mesh components"
    input Real enabled,deck[12],p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3];
    input Real surfaceKind "0 committee launch, 1 trampoline, 2 sloop hatch, 3 cabin cruiser, 4 island pad";
    input Real footShear[4,2]=zeros(4,2) "Elastic deflection in pad axes [m]";
    output Real result[12];
    output Real footShearRate[4,2];
  protected
    Real A[3,3],B[3,3],r[3],delta[3],w[3],f[3],m[3],fb[3],mb[3],y,a,b;
    Real local[3],center[3],gap[4],deckBox[8,3],roofTop[3],roofOffset[3];
    Boolean aboveDeck,nearRoof;
    Geometry.Material rubber(k=650,d=5,mu=.9,eps=.0003,v_eps=.08);
    Geometry.Material footNormal(k=rubber.k,d=rubber.d,mu=0,eps=rubber.eps,v_eps=rubber.v_eps);
    Geometry.ContactPoint pt;
    constant Real shearStiffness(unit="N/m")=160,shearDamping(unit="N.s/m")=9;
    constant Real releaseRate(unit="1/s")=40;
    Boolean padFoot;
    Real partLoad[dronePartCount],partMomentArm[dronePartCount,3],arm[3],siteVelocity[3],shearForce[2],limit;
    Real elasticRadius,offsetLength,normalLoad;
  algorithm
    result:=zeros(12);delta:=p-deck[1:3];
    footShearRate:=-releaseRate*footShear;
    B:=identity(3);
    partLoad:=zeros(dronePartCount);partMomentArm:=zeros(dronePartCount,3);w:=zeros(3);
    if enabled>.5 and delta*delta<(if surfaceKind>2.5 then 24 elseif surfaceKind<.5 then 21 else 17) then
      y:=deck[4];a:=deck[5];b:=-deck[6];
      B[1,:]:={cos(y)*cos(b),sin(y)*cos(b),-sin(b)};
      B[2,:]:={cos(y)*sin(b)*sin(a)-sin(y)*cos(a),sin(y)*sin(b)*sin(a)+cos(y)*cos(a),cos(b)*sin(a)};
      B[3,:]:=cross(B[1,:],B[2,:]);
      center:=B*delta;
      roofTop:=if surfaceKind<.5 then Rumoca.Marine.Sailing.Shore.committeePadCenter else zeros(3);
      roofOffset:=center-roofTop;
      nearRoof:=(surfaceKind<.5 or surfaceKind>3.5) and abs(roofOffset[3]+Rumoca.Marine.Sailing.Shore.landingRoofThickness/2)<.35 and
        max(abs(roofOffset[1:2])-Rumoca.Marine.Sailing.Shore.landingRoofHalf)<.31;
      if nearRoof or
         (surfaceKind>=.5 and surfaceKind<2.5 and abs(center[3]-(if surfaceKind<1.5 then .40 else .154))<.39) or
         (surfaceKind>=2.5 and surfaceKind<3.5 and center[3]>.15 and center[3]<2.58 and abs(center[2])<1.45) then
        A:=transpose(Rumoca.MultiBodyLie.Math.quaternionToT(quat));
        w:=A*bodyRate;
        deckBox:=if nearRoof then Rumoca.Marine.Sailing.Shore.landingRoofVertices(roofTop)
          elseif surfaceKind<1.5 then Rumoca.Marine.Sailing.Shore.boxVertices({-.425,0,.40},{.975,.97,.014})
          else Rumoca.Marine.Sailing.Shore.boxVertices({-.27,0,.154},{.37,.20,.0045});
        aboveDeck:=center[3]>deckBox[8,3];
        for part in 1:dronePartCount loop
          for i in 1:8 loop
            r:=A*parts[part,i,:];
            local:=B*(delta+r);
            if surfaceKind>2.5 and surfaceKind<3.5 then
              gap:=cruiserDeckGap(local,center);
            else
              // Use the upper triangle while descending onto a thin deck.
              // Its underside must not reverse the landing force after overlap.
              gap:=if aboveDeck and local[1]>=deckBox[1,1] and local[1]<=deckBox[8,1] and
                local[2]>=deckBox[1,2] and local[2]<=deckBox[8,2] then {local[3]-deckBox[8,3],0,0,1}
                else pointBoxGap(local,deckBox[1,:],deckBox[8,:]);
            end if;
            if gap[1]<.0024 then
              // Four corners of a landing foot share its original support stiffness.
              pt.gap:=gap[1];
              pt.armA:=r;
              pt.n:=transpose(B)*gap[2:4];
              pt.armB:=delta+r-pt.gap*pt.n;
              padFoot:=nearRoof and part>=6 and part<=9 and gap[4]>.99;
              (f,m,fb,mb):=Geometry.pairWrenches(pt,v,w,deck[7:9],deck[10:12],
                if padFoot then footNormal else rubber);
              result:=result+cat(1,f,m,fb,mb);
              if padFoot then
                normalLoad:=f*pt.n;
                partLoad[part]:=partLoad[part]+normalLoad;
                partMomentArm[part,:]:=partMomentArm[part,:]+normalLoad*(r-.5*pt.gap*pt.n);
              end if;
            end if;
          end for;
        end for;
      end if;
    end if;
    if surfaceKind<.5 or surfaceKind>3.5 then
      for k in 1:4 loop
        if partLoad[k+5]>.01 then
          arm:=partMomentArm[k+5,:]/partLoad[k+5];
          // Compare both bodies at the same point, including deck rotation.
          siteVelocity:=B*(v+cross(w,arm)-deck[7:9]-cross(deck[10:12],delta+arm));
          limit:=rubber.mu*partLoad[k+5];
          elasticRadius:=limit/shearStiffness;
          offsetLength:=sqrt(footShear[k,:]*footShear[k,:]+1e-20);
          // Elastic shear persists at zero slip. Above the Coulomb limit,
          // shed the excess deflection as the contact slides.
          footShearRate[k,:]:=siteVelocity[1:2]-releaseRate*
            (1-elasticRadius/max(elasticRadius,offsetLength))*footShear[k,:];
          shearForce:=-shearStiffness*footShear[k,:]-shearDamping*siteVelocity[1:2];
          shearForce:=shearForce*(limit/max(limit,sqrt(shearForce*shearForce+1e-20)));
          f:=transpose(B)*cat(1,shearForce,{0});
          result:=result+cat(1,f,cross(arm,f),-f,cross(delta+arm,-f));
        end if;
      end for;
    end if;
  end landingContact;

  function vesselContacts "Evaluate contact only for the active nearby vessel decks"
    input Real decks[4,14],p[3],quat[4],v[3],bodyRate[3],parts[dronePartCount,8,3];
    output Real wrenches[4,12];
  algorithm
    wrenches:=zeros(4,12);
    for i in 1:4 loop
      if decks[i,1]>.5 then
        wrenches[i,:]:=landingContact(decks[i,1],decks[i,3:14],p,quat,v,bodyRate,parts,decks[i,2]);
      end if;
    end for;
  end vesselContacts;

  function predictNavigation
    input Real state[9] "Position, velocity, accelerometer bias, and six covariance terms";
    input Real acceleration, step;
    output Real predicted[9];
  protected
    Real halfStepSquared, accelerationVariance, biasVariance;
  algorithm
    halfStepSquared := .5*step^2;
    accelerationVariance := .25;
    biasVariance := state[9];
    predicted[1] := state[1]+step*state[2]+halfStepSquared*(acceleration-state[3]);
    predicted[2] := state[2]+step*(acceleration-state[3]);
    predicted[3] := state[3];
    predicted[4] := state[4]+2*step*state[5]-2*halfStepSquared*state[6]+step^2*state[7]
      -2*step*halfStepSquared*state[8]+halfStepSquared^2*(biasVariance+accelerationVariance);
    predicted[5] := state[5]+step*state[7]-halfStepSquared*state[8]
      -step*(state[6]+step*state[8]-halfStepSquared*biasVariance)+halfStepSquared*step*accelerationVariance;
    predicted[6] := state[6]+step*state[8]-halfStepSquared*biasVariance;
    predicted[7] := state[7]-2*step*state[8]+step^2*(biasVariance+accelerationVariance);
    predicted[8] := state[8]-step*biasVariance;
    predicted[9] := biasVariance+.0004*step;
  end predictNavigation;

  function updateNavigation
    input Real state[9] "Position, velocity, accelerometer bias, and six covariance terms";
    input Real observation, variance;
    input Boolean positionFix;
    output Real corrected[9];
  protected
    Real covariance[3], innovation, precision;
  algorithm
    covariance := if positionFix then state[4:6] else {state[5],state[7],state[8]};
    innovation := observation-(if positionFix then state[1] else state[2]);
    precision := 1/((if positionFix then covariance[1] else covariance[2])+variance);
    corrected[1:3] := state[1:3]+precision*innovation*covariance;
    corrected[4:9] := state[4:9]-precision*{covariance[1]^2,covariance[1]*covariance[2],
      covariance[1]*covariance[3],covariance[2]^2,covariance[2]*covariance[3],covariance[3]^2};
  end updateNavigation;

  function navigateAxis
    input Real state[9], acceleration, step, gpsPosition, gpsVelocity, positionVariance, velocityVariance;
    input Boolean fixAvailable;
    output Real estimate[9];
  algorithm
    estimate := predictNavigation(state,acceleration,step);
    if fixAvailable then
      estimate := updateNavigation(estimate,gpsPosition,positionVariance,true);
      estimate := updateNavigation(estimate,gpsVelocity,velocityVariance,false);
    end if;
  end navigateAxis;

  function airVelocityFromDrag
    input Real force[3], linearDrag[3], quadraticDrag[3];
    output Real velocity[3];
  protected
    Real lo,hi,speed;
  algorithm
    // F = -v * (linearDrag + quadraticDrag * ||v||) on each body axis.
    lo := 0;
    velocity := -force./linearDrag;
    hi := sqrt(velocity*velocity);
    for i in 1:14 loop
      speed := .5*(lo+hi);
      velocity := -force./(linearDrag+quadraticDrag*speed);
      if velocity*velocity > speed^2 then
        lo := speed;
      else
        hi := speed;
      end if;
    end for;
  end airVelocityFromDrag;

  function updateWind
    input Real state[3] "East and north wind velocity, common marginal variance";
    input Real observation[2];
    input Boolean valid;
    output Real estimate[3];
  protected
    Real variance, gain;
  algorithm
    variance := min(64,state[3]+(if valid then .045 else .2));
    gain := if valid then variance/(variance+.64) else 0;
    estimate := cat(1,state[1:2]+gain*(observation-state[1:2]),{(1-gain)*variance});
  end updateWind;

  function updateEstimator
    input Real previous[37];
    input Real instant, step, position[3], velocity[3], specificForce[3], rotation[3,3];
    input Real rotorForce, mass, linearDrag[3], quadraticDrag[3];
    input Boolean gpsAvailable, windAvailable;
    output Real next[37];
  protected
    Real acceleration[3], measuredPosition[3], measuredVelocity[3], aircraftAirspeed[3];
    Boolean gpsTick;
  algorithm
    // GNSS fixes every fifth 50 Hz prediction. Add bounded deterministic
    // measurement error so that identical inputs reproduce the same flight.
    gpsTick := previous[37]<.5;
    measuredPosition := if gpsTick and gpsAvailable then position+
      {.06*sin(48.7*instant),.06*sin(31.4*instant),.09*sin(41.7*instant)} else previous[28:30];
    measuredVelocity := if gpsTick and gpsAvailable then velocity+
      {.02*sin(37.5*instant),.02*sin(43.1*instant),.03*sin(24.1*instant)} else previous[31:33];
    acceleration := rotation*specificForce-{0,0,9.80665};
    next[1:9] := navigateAxis(previous[1:9],acceleration[1],step,measuredPosition[1],measuredVelocity[1],
      .002,.0002,gpsTick and gpsAvailable);
    next[10:18] := navigateAxis(previous[10:18],acceleration[2],step,measuredPosition[2],measuredVelocity[2],
      .002,.0002,gpsTick and gpsAvailable);
    next[19:27] := navigateAxis(previous[19:27],acceleration[3],step,measuredPosition[3],measuredVelocity[3],
      .005,.0005,gpsTick and gpsAvailable);
    next[28:30] := measuredPosition;
    next[31:33] := measuredVelocity;
    next[34:36] := previous[34:36];
    if gpsTick then
      aircraftAirspeed := rotation*airVelocityFromDrag(mass*specificForce-{0,0,rotorForce},linearDrag,quadraticDrag);
      next[34:36] := updateWind(previous[34:36],{next[2],next[11]}-aircraftAirspeed[1:2],windAvailable);
    end if;
    next[37] := if previous[37]>=4 then 0 else previous[37]+1;
  end updateEstimator;

  output Real dragBody[3]=aircraft.aerodynamicDrag;
  parameter Real origin[2]={-5,0} "Default survey launch coordinates ENU";
  final parameter Real activeOrigin[2]=if islandLaunch then islandPad[1:2] else origin;
  input Real pilot,forward,left,climb,turn,stationEast,stationNorth;
  input Real stationUp=5 "Autonomous waypoint altitude in ENU metres";
  input Real raceNavigation=0 "Use the faster waypoint profile during race autopilot";
  input Real flightMode(start=0) "Manual modes: 0 position hold, 1 auto level, 2 acro";
  parameter Real maxBodyRate=4.2,maxYawRate=2.2 "Manual rate limits [rad/s]";
  final parameter Real maxThrust=4*aircraft.thrustCoefficient_N_s2*aircraft.omegaMax^2;
  final parameter Real hoverFraction=aircraft.vehicleMass_kg*9.80665/maxThrust;
  output Real position[3],quaternion[4],rotorSpeed[4];
  output Real rotorAngle[4](each start=0,each fixed=true);
  final parameter Real launchPosition[3]={activeOrigin[1],activeOrigin[2],initialAltitude};
  input Real gpsDropout(start=0) "Suppress simulated GNSS fixes when greater than .5";
  final parameter Real navigationStep=.02 "Inertial prediction interval [s]";
  final parameter Real navigationPrior[8]={0,0,.04,0,0,.01,0,.01};
  final parameter Real estimatorStart[37]=cat(1,{launchPosition[1],airborneStartVelocity[1]},navigationPrior[2:8],
    {launchPosition[2],airborneStartVelocity[2]},navigationPrior[2:8],{launchPosition[3],airborneStartVelocity[3]},
    navigationPrior[2:8],launchPosition,airborneStartVelocity,{0,0,64,0});
  output Real estimatedPosition[3],estimatedVelocity[3];
  output Real positionCovariance[3],velocityCovariance[3] "Marginal variances in East, North, Up order";
  // Calibrated nominal RDD2 drag parameters for dry flight.
  parameter Real navigationLinearDrag[3]={.12,.12,.18};
  parameter Real navigationQuadraticDrag[3]=.5*1.225*{.06,.08,.12};
  output Real estimatedWindENU[2],windCovariance,windEstimateValid;
  parameter Real holdIntegralGain=.36 "Position-loop integral gain [1/s3]";
  parameter Real maxIntegralAcceleration=6 "Bound on sustained disturbance rejection [m/s2]";
  parameter Real tiltLimit=.72 "Maximum roll or pitch for station keeping [rad]";
  parameter Real raceSpeed=14 "Maximum commanded ground speed on a clear race leg [m/s]";
  parameter Real raceBraking=2.5 "Deceleration used to plan the waypoint approach [m/s2]";
  parameter Real raceAcceleration=3 "Horizontal velocity setpoint slew limit [m/s2]";
  parameter Real raceCollectiveLimit=.8 "Fraction of maximum thrust available before reserving attitude authority";

protected
  Real waterSlip[3],waterLoad[3];
  LaunchAircraft aircraft(initialGroundClearance_m=initialAltitude-Airframe.skidDrop-bedHeight,groundAltitude=bedHeight,
    startQuaternion=airborneStartQuaternion,startBodyVelocity=transpose(initialRotation)*airborneStartVelocity,
    startBodyRate=transpose(initialRotation)*airborneStartAngularVelocity,
    release=spoolTime>=spoolDuration,releasePosition=carrierPosition-{activeOrigin[1],activeOrigin[2],0},
    releaseVelocity=transpose(carrierAttitude)*carrierVelocity,releaseQuaternion=carrierQuaternion,
    releaseRate=transpose(carrierAttitude)*deckState[10:12],
    windWorld=windENU+rotorWakeWind,exposedFraction=1-immersed,
    fluidForceWorld=waterLoad+landingWrench[1:3]+droneContactWrench[1:3]+(1-immersed)*rotorWakeWrench[1:3],
    contactMomentWorld=landingWrench[4:6]+droneContactWrench[4:6]+(1-immersed)*rotorWakeWrench[4:6]);
  Real spoolTime(unit="s",start=if carrierLaunch then 0 else -1,fixed=true);
  Boolean launchRequested;
  Real carrierFrame[3,3],carrierAttitude[3,3],carrierArm[3],carrierPosition[3],carrierVelocity[3];
  Real deckQuaternion[4],carrierQuaternion[4],carrierWeight[3],deckLocal[3],deckRelativeVelocity[3];
  Real deckTouchTime(start=0,fixed=true),dockedOffset[3](start=padRest,each fixed=true),dockedYaw(start=0,fixed=true);
  Real velocityENU[3];
  Real roofWrench[12],roofFootShearRate[4,2];
  Real roofFootShear[4,2](each start=0,each fixed=true)
    "Tangential deflection of the four landing feet in the moving roof frame [m]";
  Real islandPadWrench[12];
  Real islandFootShear[4,2](each start=0,each fixed=true)
    "Elastic tangential deflection of each foot on the island pad [m]";
  Real islandFootShearRate[4,2];
  Boolean landing,locked,aligned,landingHeightReached;
  Real landingDwell(start=0,fixed=true),landingError,descendingSpeed;
  Real landingWrench[6],minimumVesselHeight[4],nearbySand;
  discrete Real committeeImpact[12](each start=0,each fixed=true);
  Boolean positionHold,acro;
  Real throttle(start=hoverFraction,fixed=true) "Manual collective fraction; R/F adjust and release retains";
  Real gyroQ[4](start=airborneStartQuaternion,each fixed=true),rotation[3,3],bodyRate[3];
  Real target[3](start=launchPosition,each fixed=true),
    yawTarget(start=atan2(initialRotation[2,1],initialRotation[1,1]),fixed=true);
  Real attitude[3];
  Real gps[3],gpsVelocity[3];
  discrete Real estimator[37](start=estimatorStart,each fixed=true);
  Real rotorForce;
  Boolean racing;
  Real raceError[2],raceDistance,raceBearing,raceSpeedScale,raceVelocity[2];
  Real raceCommand[2](each start=0,each fixed=true),raceCommandRate[2];
  Real raceAccelerationLimit,requestedHorizontal,horizontalScale;
  Real integralAcceleration[3](each start=0,each fixed=true);
  Real forwardAcceleration,leftAcceleration,upAcceleration;
  Real minimumTargetHeight;
  Real desired[3],acceleration[3],rollTarget,pitchTarget,collective,holdCollective,contactUnload,torque[3],motorThrust[4];
equation
  rendered.pose.r=position;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(quaternion);
  rendered.nLinks=0;
  nearbySand=if noEvent(max(abs(position[1:2]-islandPad[1:2])-Rumoca.Marine.Sailing.Shore.landingRoofHalf)<0) then islandPad[3]
    else Rumoca.Marine.Sailing.Shore.seabed(position[1],position[2]);
  // Spool up on the pad. All motion above it belongs to the free airframe,
  // including an interrupted takeoff before the drone has cleared the roof.
  launchRequested=deckEnabled>.5 and motorCut<=.5 and climb>0;
  der(spoolTime)=if onCarrier<.5 then 0 elseif launchRequested then 1 else -40*spoolTime;
  when spoolTime>=spoolDuration then
    reinit(gyroQ,carrierQuaternion);
    reinit(target,carrierPosition);
    reinit(yawTarget,deckState[4]+dockedYaw);
    reinit(integralAcceleration,zeros(3));
  end when;
  deckQuaternion=Rumoca.LieGroups.SO3.EulerB321.to_Quat({deckState[4],-deckState[6],deckState[5]});
  carrierQuaternion=Rumoca.LieGroups.SO3.Quat.product(deckQuaternion,Rumoca.LieGroups.SO3.EulerB321.to_Quat({dockedYaw,0,0}));
  carrierFrame=Rumoca.LieGroups.SO3.Quat.to_DCM(deckQuaternion);
  carrierAttitude=Rumoca.LieGroups.SO3.Quat.to_DCM(carrierQuaternion);
  carrierArm=carrierFrame*dockedOffset;
  carrierPosition=deckState[1:3]+carrierArm;
  carrierVelocity=deckState[7:9]+cross(deckState[10:12],carrierArm);
  carrierWeight={0,0,-aircraft.vehicleMass_kg*9.80665}+rotorForce*carrierFrame[:,3];
  velocityENU=if onCarrier>.5 then carrierVelocity else aircraft.truth.velocityWorldEnu_m_s;
  deckLocal=transpose(carrierFrame)*(aircraft.truth.positionWorldEnu_m+{activeOrigin[1],activeOrigin[2],0}-deckState[1:3]);
  deckRelativeVelocity=velocityENU-deckState[7:9]-cross(deckState[10:12],carrierFrame*deckLocal);
  der(dockedOffset)=zeros(3);
  der(dockedYaw)=0;
  der(deckTouchTime)=if noEvent(onCarrier<.5 and deckEnabled>.5 and abs(deckLocal[1]-padRest[1])<.36 and
      abs(deckLocal[2])<.32 and abs(deckLocal[3]-padRest[3])<.12 and deckWrench[1:3]*carrierFrame[:,3]>3 and
      deckRelativeVelocity*deckRelativeVelocity<.22^2 and (autoLand>.5 or motorCut>.5)) then 1 else -6*deckTouchTime;
  when deckTouchTime>=.24 then
    reinit(spoolTime,0);
    reinit(dockedOffset,{deckLocal[1],deckLocal[2],padRest[3]});
    reinit(dockedYaw,aircraft.truth.eulerRpy_rad[3]-deckState[4]);
  end when;
  (islandPadWrench,islandFootShearRate)=landingContact(if onCarrier>.5 then 0 else 1,
    cat(1,islandPad,zeros(9)),position,quaternion,velocityENU,aircraft.truth.angularVelocityBodyFlu_rad_s,
    droneContactParts,4,footShear=islandFootShear);
  der(islandFootShear)=islandFootShearRate;
  vesselDeckWrenches=vesselContacts(vesselDecks,position,quaternion,aircraft.truth.velocityWorldEnu_m_s,aircraft.truth.angularVelocityBodyFlu_rad_s,droneContactParts);
  for i in 1:4 loop
    minimumVesselHeight[i]=if vesselDecks[i,1]>.5 and (position[1]-vesselDecks[i,3])^2+(position[2]-vesselDecks[i,4])^2<
      (if vesselDecks[i,2]>2.5 then 21 else 9) then vesselDecks[i,5]-.15 else -20;
  end for;
  for axis in 1:6 loop
    landingWrench[axis]=deckWrench[axis]+sailWrench[axis]+terrainWrench[axis]+islandPadWrench[axis]+sum(vesselDeckWrenches[:,axis]);
  end for;
  (roofWrench,roofFootShearRate)=landingContact(if onCarrier>.5 then 0 else deckEnabled,
    deckState,position,quaternion,velocityENU,aircraft.truth.angularVelocityBodyFlu_rad_s,
    droneContactParts,0,footShear=roofFootShear);
  der(roofFootShear)=roofFootShearRate;
  deckWrench=if onCarrier>.5 then cat(1,zeros(6),carrierWeight,cross(carrierArm,carrierWeight))
    else committeeImpact+roofWrench;
  sailWrench=landingContact(sailDeckEnabled,sailDeckState,position,quaternion,aircraft.truth.velocityWorldEnu_m_s,aircraft.truth.angularVelocityBodyFlu_rad_s,droneContactParts,if isCatamaran>.5 then 1 else 2);
  when sample(0,Rumoca.Simulation.Systems.contactTick) then
    committeeImpact=if noEvent(onCarrier<.5 and deckEnabled>.5) then
      committeeMeshContact(transpose(carrierFrame),deckState,position,quaternion,velocityENU,
        aircraft.truth.angularVelocityBodyFlu_rad_s,droneContactParts,windENU[1:2]) else zeros(12);
    terrainWrench=(if noEvent(onCarrier<.5 and abs(position[1]-Rumoca.Marine.Sailing.Shore.islandCenter[1])<Rumoca.Marine.Sailing.Shore.surveyHalfWidth+droneContactRadius and
      abs(position[2]-Rumoca.Marine.Sailing.Shore.islandCenter[2])<Rumoca.Marine.Sailing.Shore.surveyHalfHeight+droneContactRadius)
      then terrainContact(position,quaternion,velocityENU,aircraft.truth.angularVelocityBodyFlu_rad_s,
        droneContactParts,droneContactRadius,droneContactLower,droneContactUpper)
      else zeros(6))+
      (if noEvent(onCarrier<.5 and abs(position[1]-40)<17+droneContactRadius and abs(position[2]-36)<19+droneContactRadius and position[3]<19+droneContactRadius)
      then structureContact(position,quaternion,velocityENU,aircraft.truth.angularVelocityBodyFlu_rad_s,
        droneContactParts,islandStructures,droneContactFaces) else zeros(6))+
      (if noEvent(onCarrier<.5 and abs(position[1]-40)<4 and abs(position[2]-21.5)<5 and position[3]<4)
      then structureContact(position,quaternion,velocityENU-{0,0,panelSpeed*min(1,max(0,(25.46-position[2])/max(1,25.46-movingPanels[2,2])))},
        aircraft.truth.angularVelocityBodyFlu_rad_s,droneContactParts,movingPanels,droneContactFaces) else zeros(6))+
      (if noEvent(onCarrier<.5 and abs(position[1]-36)<13+droneContactRadius and abs(position[2]-40)<8+droneContactRadius and position[3]<13+droneContactRadius)
      then trunkContact(position,quaternion,velocityENU,aircraft.truth.angularVelocityBodyFlu_rad_s,
        droneContactParts,islandTrunks) else zeros(6));
    droneContactWrench=droneMeshContacts(droneTraffic,position,quaternion,aircraft.truth.velocityWorldEnu_m_s,
      aircraft.truth.angularVelocityBodyFlu_rad_s,droneContactParts,droneContactRadius,droneContactFaces);
  end when;
  position=if onCarrier>.5 then carrierPosition else aircraft.truth.positionWorldEnu_m+{activeOrigin[1],activeOrigin[2],0};
  quaternion=if onCarrier>.5 then carrierQuaternion else aircraft.truth.quaternionWorldBody;
  immersed=min(1,max(0,.5+(waterLevel-position[3])/bodyHeight));
  waterSlip=currentENU-velocityENU;
  waterLoad=immersed*1025*({0,0,9.80665*displacedVolume}+.5*waterDragArea*sqrt(waterSlip*waterSlip+1e-12)*waterSlip);
  rotorSpeed=aircraft.motorOmega_rad_s;
  (rotorWakeWind,rotorWakeWrench)=rotorWake(position,quaternion,rotorSpeed,windENU,rotorWakeTraffic,
    aircraft.rotorGeometry.positionBodyFlu_m,aircraft.thrustCoefficient_N_s2,aircraft.hoverRotorSpeed_rad_s,
    aircraft.omegaMax,propellerRadius,washThrustSensitivity);
  der(rotorAngle)=aircraft.rotorGeometry.spinDirection.*rotorSpeed;
  when sample(0,.02) then
    estimator=if onCarrier>.5 then
      cat(1,{position[1],velocityENU[1]},navigationPrior[2:8],{position[2],velocityENU[2]},navigationPrior[2:8],
        {position[3],velocityENU[3]},navigationPrior[2:8],position,velocityENU,{0,0,64,0})
    else updateEstimator(pre(estimator),time,if time<navigationStep/2 then 0 else navigationStep,
      position,velocityENU,aircraft.imu.specificForceBodyFlu_m_s2,rotation,rotorForce,
      aircraft.vehicleMass_kg,navigationLinearDrag,navigationQuadraticDrag,gpsDropout<=.5,
      motorCut<=.5 and immersed<.01 and position[3]>bedHeight+.25 and bodyRate*bodyRate<4
      and landingWrench*landingWrench<.01 and rotorForce>.25*aircraft.vehicleMass_kg*9.80665);
  end when;
  gps=estimator[28:30];
  gpsVelocity=estimator[31:33];
  estimatedPosition={estimator[1],estimator[10],estimator[19]};
  estimatedVelocity={estimator[2],estimator[11],estimator[20]};
  positionCovariance={estimator[4],estimator[13],estimator[22]};
  velocityCovariance={estimator[7],estimator[16],estimator[25]};
  // Body-rate gyro integration starts from the calibrated level launch pose.
  bodyRate=aircraft.imu.angularVelocityBodyFlu_rad_s;
  der(gyroQ)=Rumoca.LieGroups.SO3.Quat.kinematics(gyroQ,bodyRate);
  rotation=if onCarrier>.5 then carrierAttitude else Rumoca.LieGroups.SO3.Quat.to_DCM(gyroQ);
  rotorForce=aircraft.thrustCoefficient_N_s2*(rotorSpeed*rotorSpeed);
  estimatedWindENU=estimator[34:35];
  windCovariance=estimator[36];
  windEstimateValid=if windCovariance<1 then 1 else 0;
  attitude={atan2(rotation[3,2],rotation[3,3]),atan2(-rotation[3,1],sqrt(rotation[1,1]^2+rotation[2,1]^2)),atan2(rotation[2,1],rotation[1,1])};
  landing=autoLand>.5 and onCarrier<.5 and motorCut<=.5;
  locked=landingCue[1]>.5 and landingCue[4]>0;
  landingError=sqrt(landingCue[2]^2+landingCue[3]^2);
  aligned=locked and landingError<max(.09,min(.28,.12*landingCue[4]));
  descendingSpeed=if not aligned then 0 else min(.55,max(.085,.40*landingCue[4]));
  landingHeightReached=landingRange[1]>.5 and landingRange[2]>.07 and landingRange[2]<.145 and
    locked and landingError<.14 and abs(velocityENU[3])<.30;
  der(landingDwell)=if landing and (landingDwell>.30 or landingHeightReached) then max(0,2*(1-landingDwell)) else -4*landingDwell;
  landingState=if not landing then 0 elseif landingDwell>.30 then 4 elseif not locked then 1 elseif aligned then 3 else 2;
  positionHold=landing or pilot<=.5 or flightMode<.5;
  acro=not landing and pilot>.5 and flightMode>1.5;
  racing=not landing and pilot<=.5 and raceNavigation>.5 and motorCut<=.5;
  der(yawTarget)=if not positionHold then 12*atan2(sin(attitude[3]-yawTarget),cos(attitude[3]-yawTarget))
    elseif pilot>.5 then turn
    elseif racing and raceDistance>1 then max(-maxYawRate,min(maxYawRate,2*atan2(sin(raceBearing-yawTarget),cos(raceBearing-yawTarget))))
    else 0;
  der(throttle)=if positionHold then 8*(max(0,min(1,collective/maxThrust))-throttle)
    elseif (throttle>=1 and climb>0) or (throttle<=0 and climb<0) then 0 else .45*climb;
  raceError={stationEast,stationNorth}-estimatedPosition[1:2];
  raceDistance=sqrt(raceError*raceError);
  raceBearing=if noEvent(raceDistance>1) then atan2(raceError[2],raceError[1]) else yawTarget;
  // Slow down if the aircraft is losing height or approaching motor saturation.
  raceSpeedScale=noEvent(max(.15,1-.65*max(0,stationUp-estimatedPosition[3]-.35)
    -.20*max(0,-estimatedVelocity[3]-.25)-1.8*max(0,max(rotorSpeed)/aircraft.omegaMax-.88)));
  // Keep cruise speed on long legs and retain the braking approach to the waypoint.
  raceVelocity=noEvent(min(raceSpeed*raceSpeedScale/max(.001,raceDistance),
    2*raceBraking/(raceBraking+sqrt(raceBraking^2+2*raceBraking*raceDistance))))*raceError;
  raceCommandRate=4*(raceVelocity-raceCommand);
  der(raceCommand)=if racing then noEvent(min(1,raceAcceleration/max(.001,sqrt(raceCommandRate*raceCommandRate))))*raceCommandRate
    else -8*raceCommand;
  desired=if landing then (if locked then {landingCue[5]+max(-.85,min(.85,.7*landingCue[2])),
    landingCue[6]+max(-.85,min(.85,.7*landingCue[3])),-descendingSpeed} else zeros(3))
    elseif pilot>.5 then {2*(forward*cos(yawTarget)-left*sin(yawTarget)),2*(forward*sin(yawTarget)+left*cos(yawTarget)),climb}
    elseif racing then cat(1,raceCommand,{max(-1,min(1,stationUp-target[3]))})
    else {max(-2,min(2,stationEast-target[1])),max(-2,min(2,stationNorth-target[2])),max(-1,min(1,stationUp-target[3]))};
  der(target[1])=if landing then estimatedVelocity[1]+5*(estimatedPosition[1]+
    (if locked then landingCue[2] else 0)-target[1])
    elseif positionHold and not racing then desired[1] else estimatedVelocity[1]+10*(estimatedPosition[1]-target[1]);
  der(target[2])=if landing then estimatedVelocity[2]+5*(estimatedPosition[2]+
    (if locked then landingCue[3] else 0)-target[2])
    elseif positionHold and not racing then desired[2] else estimatedVelocity[2]+10*(estimatedPosition[2]-target[2]);
  minimumTargetHeight=max(max(minimumVesselHeight),if deckEnabled>.5 and (position[1]-deckState[1])^2+(position[2]-deckState[2])^2<16 then deckState[3]+.35 elseif sailDeckEnabled>.5 and (position[1]-sailDeckState[1])^2+(position[2]-sailDeckState[2])^2<9 then sailDeckState[3]-.15 elseif nearbySand>-.3 then nearbySand-.12 elseif max(minimumVesselHeight)>-20 then -20 else 1);
  der(target[3])=if landing then (if aligned then max(desired[3],4*(estimatedPosition[3]-landingCue[4]-.07-target[3]))
    else 5*(estimatedPosition[3]-target[3]))
    elseif not positionHold then estimatedVelocity[3]+10*(estimatedPosition[3]-target[3])
    else max(desired[3],-4*max(0,target[3]-minimumTargetHeight));
  for i in 1:3 loop
    der(integralAcceleration[i])=if landingDwell>.30 or not positionHold or motorCut>.5 or immersed>.5 then -integralAcceleration[i]
      elseif racing and i<3 then noEvent(max(-maxIntegralAcceleration,min(maxIntegralAcceleration,
        integralAcceleration[i]+.9*(desired[i]-estimatedVelocity[i]))))-integralAcceleration[i]
      elseif (integralAcceleration[i]>=maxIntegralAcceleration and target[i]>estimatedPosition[i]) or
             (integralAcceleration[i]<=-maxIntegralAcceleration and target[i]<estimatedPosition[i]) then 0
      else holdIntegralGain*(target[i]-estimatedPosition[i]);
  end for;
  acceleration=1.4*(target-estimatedPosition)+2.4*(desired-estimatedVelocity)+integralAcceleration;
  upAcceleration=max(1,9.80665+acceleration[3]);
  // Allocate lift first and keep thrust available for attitude corrections.
  raceAccelerationLimit=noEvent(min(upAcceleration*tan(tiltLimit),
    sqrt(max(0,(raceCollectiveLimit*maxThrust/aircraft.vehicleMass_kg)^2-upAcceleration^2))));
  requestedHorizontal=sqrt(acceleration[1]^2+acceleration[2]^2);
  horizontalScale=if racing then noEvent(min(1,raceAccelerationLimit/max(.001,requestedHorizontal))) else 1;
  forwardAcceleration=horizontalScale*(cos(attitude[3])*acceleration[1]+sin(attitude[3])*acceleration[2]);
  leftAcceleration=horizontalScale*(-sin(attitude[3])*acceleration[1]+cos(attitude[3])*acceleration[2]);
  pitchTarget=if not positionHold then tiltLimit*max(-1,min(1,forward)) else max(-tiltLimit,min(tiltLimit,atan2(forwardAcceleration,upAcceleration)));
  rollTarget=if not positionHold then -tiltLimit*max(-1,min(1,left)) else max(-tiltLimit,min(tiltLimit,atan2(-leftAcceleration,sqrt(forwardAcceleration^2+upAcceleration^2))));
  holdCollective=aircraft.vehicleMass_kg*(9.80665+acceleration[3])/max(.5,cos(attitude[1])*cos(attitude[2]));
  // Blend thrust out as the landing gear takes load. A hard force threshold
  // would switch thrust at every crossing during compliant deck contact.
  contactUnload=if landing and aligned then noEvent(max(0,min(1,(.22-landingCue[4])/.04))*
    max(0,min(1,(deckWrench[3]+islandPadWrench[3])/.8))) else 0;
  collective=if positionHold then (1-contactUnload)*holdCollective+contactUnload*.84*aircraft.vehicleMass_kg*9.80665
    else maxThrust*max(0,min(1,throttle));
  torque={if acro then -.23*maxBodyRate*max(-1,min(1,left)) else .86*atan2(sin(rollTarget-attitude[1]),cos(rollTarget-attitude[1])),
    if acro then .23*maxBodyRate*max(-1,min(1,forward)) else .86*(pitchTarget-attitude[2]),
    if positionHold then .42*atan2(sin(yawTarget-attitude[3]),cos(yawTarget-attitude[3])) else .18*maxYawRate*turn}
    -{.23*bodyRate[1],.23*bodyRate[2],.18*bodyRate[3]};
  for k in 1:4 loop
    // The RDD2 effectiveness matrix has orthogonal rows. Use its actual motor order.
    motorThrust[k]=collective/4+sum(aircraft.rotorEffectiveness[j+1,k]*torque[j]/
      (aircraft.rotorEffectiveness[j+1,:]*aircraft.rotorEffectiveness[j+1,:]) for j in 1:3);
    aircraft.commands.motor[k]=if motorCut>.5 or immersed>.5 or (landing and landingDwell>.30) or (onCarrier>.5 and not launchRequested) then 0
      elseif onCarrier>.5 then aircraft.hoverRotorSpeed_rad_s/aircraft.omegaMax
      else sqrt(max(0,min(aircraft.omegaMax^2,motorThrust[k]/aircraft.thrustCoefficient_N_s2)))/aircraft.omegaMax;
  end for;
end Rdd2Survey;
