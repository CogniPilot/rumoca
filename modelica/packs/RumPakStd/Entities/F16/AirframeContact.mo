within RumPakStd.Entities.F16;
model AirframeContact "Fuselage and wing contact with the ECS terrain and obstacle boxes"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  constant Integer nProbes=Rig.airframeProbeCount;
  constant Real centres[nProbes,3]=[
    4.5,0,-0.20;1.1,0,-0.47;-5.6,0,-0.10;-3.14,4.84,0.11;-3.14,-4.84,0.11;
    -7.16,0,-0.11;-7.18,0,3.48;2.92,0,-0.82;2.78,0,1.166;3.55,0,1.064;
    -2.66,0,-0.30;3.54,0,-0.12;6.24,0,-0.10;0.02,0.87,-0.07;0.02,-0.87,-0.07;
    -3.30,2.42,0.10;-3.30,-2.42,0.10;
    7.11,0,-0.12;5.39,0,-0.15;-0.94,0,-0.28;-4.12,0,-0.20;
    -6.01,0,1.74;-6.60,0,2.61;-6.35,2.62,-0.305;-6.35,-2.62,-0.305;
    -2.85,3.69,0.11;-2.85,-3.69,0.11;-0.52,2.10,0.15;-0.52,-2.10,0.15];
  constant Real radii[nProbes]={0.46,0.62,0.58,0.24,0.24,0.46,0.24,0.37,0.39,0.32,
    0.60,0.53,0.28,0.30,0.30,0.22,0.22,
    0.14,0.41,0.65,0.61,0.20,0.18,0.16,0.16,0.19,0.19,0.18,0.18};
  constant Real contactShare[nProbes]={1,1,1,1,1,1,1,1,1,1,0.58,0.58,0.61,0.49,0.49,0.55,0.55,
    0.45,0.48,0.54,0.54,0.36,0.36,0.35,0.35,0.42,0.42,0.40,0.40};
  final constant Real boundsRadius=max({sqrt(centres[i,:]*centres[i,:])+radii[i] for i in 1:nProbes})
    "Sphere enclosing the airframe probes at every attitude";

  input Real surfaceLoss[5]=zeros(5);
  input Real position[3];
  input Real orientation[4];
  input Real velocity[3];
  input Real spin[3];
  parameter Integer nObstacles(min=0)=0;
  input Real terrain[nProbes] "Height from the world terrain query at each probe";
  input Real boxes[nObstacles,7]=zeros(nObstacles,7) "World boxes in centre, half-extents, yaw order";
  output Real probePosition[nProbes,3];
  output Real probeOffset[nProbes,3];
  output Real probeRadius[nProbes];
  output Real wrench[6] "Body-forward-right-down force and moment";
  output Real absorbedEnergy(unit="J",start=0,fixed=true);
  output Real wingEnergy[2](each unit="J",each start=0,each fixed=true);
  output Real tailEnergy[3](each unit="J",each start=0,each fixed=true);
  Real impactLoss[5]={
    min(1,wingEnergy[1]/85000),min(1,wingEnergy[2]/85000),
    min(1,tailEnergy[1]/45000),min(1,tailEnergy[2]/45000),min(1,tailEnergy[3]/60000)};
  output Real surfaceDamage[5]={max(impactLoss[i],surfaceLoss[i]) for i in 1:5}
    "Left and right wing, left and right stabilator, vertical tail";
  output Real damage(min=0,max=1)=min(1,absorbedEnergy/350000) "Approximate airframe damage";
  discrete output Real crashTime(unit="s",start=-1,fixed=true);

  function responseAt "Damped normal and friction response at an ECS contact witness"
    input Real contact[7];
    input Real velocity[3], spin[3];
    output Real response[7] "ENU force, ENU moment, and dissipated power";
  protected
    Real gap,normal[3],arm[3],motion[3],normalSpeed,normalLoad,impactDamping,slip[3],drag[3],force[3];
  algorithm
    response:=zeros(7);
    gap:=contact[1];
    if gap<0 then
      normal:=contact[2:4];
      arm:=contact[5:7];
      motion:=velocity+cross(spin,arm);
      normalSpeed:=motion*normal;
      impactDamping:=50000*min(1,-gap/0.02);
      normalLoad:=max(0,-540000*gap-impactDamping*normalSpeed);
      slip:=motion-normalSpeed*normal;
      drag:=-0.38*normalLoad*slip/max(0.7,sqrt(slip*slip));
      force:=normalLoad*normal+drag;
      response:=cat(1,force,cross(arm,force),{
        max(0,min(normalLoad,impactDamping*max(0,-normalSpeed))*(-normalSpeed)-drag*slip)});
    end if;
  end responseAt;

  function attachedProbes "Map each structural part to all of its contact points"
    input Integer part[:];
    input Real present[6];
    output Real scale[size(part,1)];
  algorithm
    for i in 1:size(part,1) loop
      scale[i]:=present[part[i]+1];
    end for;
  end attachedProbes;

  function rotateProbes "Rotate the local collider and shorten the two canopy supports as the shell crushes"
    input Real frame[3,3],local[:,3],compression;
    output Real offsets[size(local,1),3];
  protected
    Real arm[3];
  algorithm
    for i in 1:size(local,1) loop
      arm:=local[i,:];
      if i==9 or i==10 then
        arm[3]:=arm[3]-.14*compression;
      end if;
      offsets[i,:]:=frame*arm;
    end for;
  end rotateProbes;

  function responses "Total force, moment and absorbed power for the shell and five breakable surfaces"
    import Contacts=Rumoca.Simulation.Systems.SurfaceContacts;
    input Real origin[3],offsets[:,3],radius[:],ground[:],obstacles[:,7],enclosure;
    input Real linear[3],angular[3],scale[:];
    input Integer part[:];
    output Real result[12];
  protected
    Real contact[size(offsets,1),10],load[7];
  algorithm
    result:=zeros(12);
    if origin[3]-enclosure>max(ground) and not Contacts.nearBox(origin,enclosure,obstacles) then
      return;
    end if;
    contact:=Contacts.sampleProbes(origin,offsets,radius,ground,obstacles,
      fill({0,0,1},size(offsets,1)),zeros(size(obstacles,1),3),enclosure,0);
    for i in 1:size(offsets,1) loop
      if contact[i,1]<0 and scale[i]>0 then
        load:=scale[i]*responseAt(contact[i,1:7],linear,angular);
        result[1:7]:=result[1:7]+load;
        if part[i]>0 then
          result[7+part[i]]:=result[7+part[i]]+load[7];
        end if;
      end if;
    end for;
  end responses;

protected
  Real rotation[3,3]=Quat.to_DCM(orientation);
  Real velocityENU[3]=rotation*{velocity[1],-velocity[2],-velocity[3]};
  Real spinENU[3]=rotation*{spin[1],-spin[2],-spin[3]};
  constant Integer surface[nProbes]={0,0,0,1,2,0,5,0,0,0,0,0,0,0,0,1,2,0,0,0,0,5,5,3,4,1,2,1,2};
  Real present[6]=cat(1,{1.0},{if surfaceDamage[i]<1 then 1.0 else 0.0 for i in 1:5});
  Real attached[nProbes]=attachedProbes(surface,present);
  Real loads[12],force[3],moment[3];
  Real crush=noEvent(max(0,(damage-0.65)/0.35));
equation
  probeOffset=rotateProbes(rotation,centres,crush);
  probePosition=fill(position,nProbes)+probeOffset;
  for i in 1:nProbes loop
    probeRadius[i]=attached[i]*(radii[i]-(if i==9 or i==10 then 0.07*crush else 0));
  end for;
  loads=responses(position,probeOffset,probeRadius,terrain,boxes,boundsRadius,
    velocityENU,spinENU,attached.*contactShare,surface);
  force=transpose(rotation)*loads[1:3];
  moment=transpose(rotation)*loads[4:6];
  wrench={force[1],-force[2],-force[3],moment[1],-moment[2],-moment[3]};
  der(absorbedEnergy)=loads[7];
  der(wingEnergy)=loads[8:9];
  der(tailEnergy)=loads[10:12];
  when damage>=1 then
    crashTime=time;
  end when;
end AirframeContact;
