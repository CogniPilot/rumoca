// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Systems;
model RadioPropagation "Sample direct radio links and single-point radar echoes from the ECS scene"
  parameter Integer nEntities(min=0)=0;
  parameter Integer maxLinks(min=0)=0 "Link capacity of each connected pose slot";
  parameter Integer nPaths(min=0)=0 "Number of configured path slots";
  parameter Integer nTriangles(min=0)=0 "Number of RF occluder triangles";
  parameter Real samplePeriod(unit="s",min=Modelica.Constants.small)=0.02;
  parameter Integer transmitter[nPaths](each min=1,each max=nEntities);
  parameter Integer receiver[nPaths](each min=1,each max=nEntities);
  parameter Integer reflector[nPaths](each min=0,each max=nEntities)=fill(0,nPaths)
    "Scatterer slot, or zero for a direct link";
  parameter Real frequency[nPaths](each unit="Hz",each min=Modelica.Constants.small);
  parameter Real crossSection[nPaths](each unit="m2",each min=0)=fill(1,nPaths)
    "Isotropic, co-polarized point radar cross section";
  parameter Real txOffset[nPaths,3](each unit="m")=zeros(nPaths,3);
  parameter Real rxOffset[nPaths,3](each unit="m")=zeros(nPaths,3);
  parameter Real reflectorOffset[nPaths,3](each unit="m")=zeros(nPaths,3);
  parameter Integer triangleEntity[nTriangles](each min=1,each max=nEntities)
    "ECS owner of each radio-opaque triangle";
  parameter Real localTriangles[nTriangles,3,3](each unit="m")
    "RF mesh vertices in their owners' root frames";

  Core.RenderedSlot entities[nEntities](each maxLinks=maxLinks)
    "Use the same pose providers as the Render system";
  input Real velocity[nEntities,3](each unit="m/s") "Root linear velocities in ENU";
  input Real angularVelocity[nEntities,3](each unit="rad/s")=zeros(nEntities,3)
    "Root angular velocities in ENU";
  input Boolean triangleEnabled[nTriangles]=fill(true,nTriangles);
  discrete output Real sampleTime(unit="s") "Simulation time of the scene observation";
  discrete output Boolean valid[nPaths];
  discrete output Real delay[nPaths](each unit="s") "Absolute propagation delay";
  discrete output Real doppler[nPaths](each unit="Hz") "Positive for a decreasing path length";
  discrete output Real gain[nPaths,2] "Real and imaginary baseband coefficient at sampleTime";
  discrete output Real departure[nPaths,3] "Unit directions pointing away from transmitters";
  discrete output Real arrival[nPaths,3] "Unit directions pointing away from receivers";

protected
  Real scenePose[nEntities,7];
  final parameter Integer scatterer[nPaths]={if reflector[i]==0 then transmitter[i] else reflector[i] for i in 1:nPaths};
  function clearLeg "Check the open segment against the enabled radio geometry"
    input Real from[3],to[3];
    input Real triangles[:,3,3];
    input Real normal[size(triangles,1),3];
    input Boolean enabled[size(triangles,1)];
    output Boolean clear;
  protected
    constant Real clearance=1e-8 "Endpoint exclusion and geometric tolerance [m]";
    Real direction[3],distance,nearest[2,3],separation[3];
    Real a[3],b[3];
  algorithm
    direction:=to-from;
    distance:=sqrt(direction*direction);
    clear:=true;
    if distance<=4*clearance then
      return;
    end if;
    a:=from+(2*clearance/distance)*direction;
    b:=to-(2*clearance/distance)*direction;
    for i in 1:size(triangles,1) loop
      if enabled[i] and normal[i,:]*normal[i,:]>.5 then
        nearest:= Rumoca.Collision.closestSegmentTriangle(a,b,triangles[i,:,:],normal[i,:]);
        separation:=nearest[1,:]-nearest[2,:];
        if separation*separation<=clearance^2 then
          clear:=false;
          break;
        end if;
      end if;
    end for;
  end clearLeg;

  function measurePath "Isotropic free-space path or single-scatterer echo"
    input Real tx[3],rx[3],target[3],txVelocity[3],rxVelocity[3],targetVelocity[3];
    input Real frequency,crossSection;
    input Boolean reflected;
    input Real triangles[:,3,3];
    input Real normal[size(triangles,1),3];
    input Boolean enabled[size(triangles,1)];
    output Boolean valid;
    output Real delay,doppler,gain[2],departure[3],arrival[3];
  protected
    constant Real c=Modelica.Constants.c,pi=Modelica.Constants.pi;
    Real first[3],last[3],distanceA,distanceB,pathLength,rate,wavelength,amplitude,phase;
  algorithm
    valid:=false;
    delay:=0;
    doppler:=0;
    gain:=zeros(2);
    departure:=zeros(3);
    arrival:=zeros(3);
    first:=if reflected then target-tx else rx-tx;
    distanceA:=sqrt(first*first);
    if distanceA<=1e-8 or frequency<=0 then
      return;
    end if;
    wavelength:=c/frequency;
    last:=if reflected then rx-target else first;
    distanceB:=sqrt(last*last);
    if distanceB<=1e-8 then
      return;
    end if;
    if reflected and crossSection<=0 then
      return;
    end if;
    if not clearLeg(tx,if reflected then target else rx,triangles,normal,enabled) then
      return;
    end if;
    if reflected and not clearLeg(target,rx,triangles,normal,enabled) then
      return;
    end if;
    if reflected then
      pathLength:=distanceA+distanceB;
      rate:=(targetVelocity-txVelocity)*first/distanceA+(rxVelocity-targetVelocity)*last/distanceB;
      amplitude:=wavelength*sqrt(crossSection/(4*pi))/(4*pi*distanceA*distanceB);
    else
      pathLength:=distanceA;
      rate:=(rxVelocity-txVelocity)*first/distanceA;
      amplitude:=wavelength/(4*pi*distanceA);
    end if;
    arrival:=-last/distanceB;
    departure:=first/distanceA;
    delay:=pathLength/c;
    doppler:=-rate/wavelength;
    phase:=-2*pi*mod(frequency*delay,1);
    gain:=amplitude*{cos(phase),sin(phase)};
    valid:=true;
  end measurePath;

  function observeScene "Evaluate all configured paths on one scene snapshot"
    input Real pose[:,7],velocity[size(pose,1),3],angularVelocity[size(pose,1),3];
    input Integer transmitter[:],receiver[size(transmitter,1)],scatterer[size(transmitter,1)];
    input Boolean reflected[size(transmitter,1)];
    input Real frequency[size(transmitter,1)],crossSection[size(transmitter,1)];
    input Real txOffset[size(transmitter,1),3],rxOffset[size(transmitter,1),3],targetOffset[size(transmitter,1),3];
    input Real localTriangles[:,3,3];
    input Integer triangleEntity[size(localTriangles,1)];
    input Boolean triangleEnabled[size(localTriangles,1)];
    output Boolean valid[size(transmitter,1)];
    output Real delay[size(transmitter,1)],doppler[size(transmitter,1)];
    output Real gain[size(transmitter,1),2],departure[size(transmitter,1),3],arrival[size(transmitter,1),3];
  protected
    Real rotation[size(pose,1),3,3];
    Real triangles[size(localTriangles,1),3,3],normal[size(localTriangles,1),3];
    Real txArm[3],rxArm[3],targetArm[3];
    Real pathDelay,pathDoppler,pathGain[2],pathDeparture[3],pathArrival[3];
    Boolean pathValid;
    Integer owner,tx,rx,target;
  algorithm
    for i in 1:size(pose,1) loop
      rotation[i,:,:] := Rumoca.LieGroups.SO3.Quat.to_DCM(pose[i,4:7]);
    end for;
    for i in 1:size(localTriangles,1) loop
      owner := triangleEntity[i];
      for vertex in 1:3 loop
        triangles[i,vertex,:] := pose[owner,1:3]+rotation[owner,:,:]*localTriangles[i,vertex,:];
      end for;
      normal[i,:] := Rumoca.Collision.triangleUnitNormal(triangles[i,:,:]);
    end for;
    for i in 1:size(transmitter,1) loop
      tx := transmitter[i];
      rx := receiver[i];
      target := scatterer[i];
      txArm := rotation[tx,:,:]*txOffset[i,:];
      rxArm := rotation[rx,:,:]*rxOffset[i,:];
      targetArm := rotation[target,:,:]*targetOffset[i,:];
      (pathValid,pathDelay,pathDoppler,pathGain,pathDeparture,pathArrival) := measurePath(
        pose[tx,1:3]+txArm,pose[rx,1:3]+rxArm,pose[target,1:3]+targetArm,
        velocity[tx,:]+cross(angularVelocity[tx,:],txArm),
        velocity[rx,:]+cross(angularVelocity[rx,:],rxArm),
        velocity[target,:]+cross(angularVelocity[target,:],targetArm),
        frequency[i],crossSection[i],reflected[i],triangles,normal,triangleEnabled);
      valid[i] := pathValid;
      delay[i] := pathDelay;
      doppler[i] := pathDoppler;
      gain[i,:] := pathGain;
      departure[i,:] := pathDeparture;
      arrival[i,:] := pathArrival;
    end for;
  end observeScene;

equation
  for i in 1:nEntities loop
    scenePose[i,:]=cat(1,entities[i].pose.r,entities[i].pose.q);
  end for;
  when sample(0,samplePeriod) then
    sampleTime=time;
    (valid,delay,doppler,gain,departure,arrival)=observeScene(
      scenePose,velocity,angularVelocity,transmitter,receiver,scatterer,{reflector[i]<>0 for i in 1:nPaths},
      frequency,crossSection,txOffset,rxOffset,reflectorOffset,localTriangles,triangleEntity,triangleEnabled);
  end when;

  annotation(Documentation(info="<html>
<p>Every path is evaluated at the same sampled scene time. Opaque triangles
carry their owners' root poses from the same ECS ports used by the renderer.
Path endpoints may be mounted off the root. The velocity of a mounted point
includes its rotational contribution.</p>
<p>The direct path uses free-space spreading. A single point reflector
adds radar cross section and the losses and delay of both legs.
The coefficient uses the carrier phase for the absolute delay. Invalid paths
publish zero delay, Doppler, gain and directions until the path is visible.</p>
</html>"));
end RadioPropagation;
