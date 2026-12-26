within RumPakStd.Entities.F16;
model AirframeContact "Fuselage and wing contact with the ECS terrain and obstacle boxes"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  constant Integer nProbes=Rig.airframeProbeCount;
  constant Real centres[nProbes,3]=[
    4.5,0,-0.20;1.1,0,-0.47;-5.6,0,-0.10;-3.14,4.84,0.11;-3.14,-4.84,0.11;
    -7.16,0,-0.11;-7.18,0,3.48;2.92,0,-0.82;2.32,0,1.07;3.55,0,0.81;
    -2.66,0,-0.30;3.54,0,-0.12;6.24,0,-0.10;0.02,0.87,-0.07;0.02,-0.87,-0.07;
    -3.30,2.42,0.10;-3.30,-2.42,0.10;
    7.11,0,-0.12;5.39,0,-0.15;-0.94,0,-0.28;-4.12,0,-0.20;
    -6.01,0,1.74;-6.60,0,2.61;-6.35,2.62,0.10;-6.35,-2.62,0.10;
    -2.85,3.69,0.11;-2.85,-3.69,0.11;-0.52,2.10,0.15;-0.52,-2.10,0.15];
  constant Real radii[nProbes]={0.46,0.62,0.58,0.24,0.24,0.46,0.24,0.37,0.39,0.32,
    0.60,0.53,0.28,0.30,0.30,0.22,0.22,
    0.14,0.41,0.65,0.61,0.20,0.18,0.16,0.16,0.19,0.19,0.18,0.18};
  constant Real contactShare[nProbes]={1,1,1,1,1,1,1,1,1,1,0.58,0.58,0.61,0.49,0.49,0.55,0.55,
    0.45,0.48,0.54,0.54,0.36,0.36,0.35,0.35,0.42,0.42,0.40,0.40};
  final constant Real boundsRadius=max({sqrt(centres[i,:]*centres[i,:])+radii[i] for i in 1:nProbes})
    "Sphere enclosing the airframe probes at every attitude";

  input Real position[3];
  input Real orientation[4];
  input Real velocity[3];
  input Real spin[3];
  input Real witnesses[nProbes,7] "Signed gap, world normal, and contact arm";
  output Real probePosition[nProbes,3];
  output Real probeOffset[nProbes,3];
  output Real probeRadius[nProbes];
  output Real wrench[6] "Body-forward-right-down force and moment";
  output Real absorbedEnergy(unit="J",start=0,fixed=true);
  output Real wingEnergy[2](each unit="J",each start=0,each fixed=true);
  output Real tailEnergy[3](each unit="J",each start=0,each fixed=true);
  output Real surfaceDamage[5]={
    min(1,wingEnergy[1]/85000),min(1,wingEnergy[2]/85000),
    min(1,tailEnergy[1]/45000),min(1,tailEnergy[2]/45000),min(1,tailEnergy[3]/60000)}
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

protected
  Real rotation[3,3]=Quat.to_DCM(orientation);
  Real velocityENU[3]=rotation*{velocity[1],-velocity[2],-velocity[3]};
  Real spinENU[3]=rotation*{spin[1],-spin[2],-spin[3]};
  constant Integer surface[nProbes]={0,0,0,1,2,0,5,0,0,0,0,0,0,0,0,1,2,0,0,0,0,5,5,3,4,1,2,1,2};
  Real attached[nProbes];
  Real loads[nProbes,7],force[3],moment[3];
  Real crush=noEvent(max(0,(damage-0.65)/0.35));
equation
  for i in 1:nProbes loop
    probeOffset[i,:]=rotation*(centres[i,:]-{0,0,if i==9 or i==10 then 0.14*crush else 0});
    probePosition[i,:]=position+probeOffset[i,:];
    attached[i]=if surface[i]==0 or surfaceDamage[max(1,surface[i])]<1 then 1 else 0;
    probeRadius[i]=attached[i]*(radii[i]-(if i==9 or i==10 then 0.07*crush else 0));
    loads[i,:]=attached[i]*contactShare[i]*responseAt(witnesses[i,:],velocityENU,spinENU);
  end for;
  force=transpose(rotation)*{sum(loads[:,1]),sum(loads[:,2]),sum(loads[:,3])};
  moment=transpose(rotation)*{sum(loads[:,4]),sum(loads[:,5]),sum(loads[:,6])};
  wrench={force[1],-force[2],-force[3],moment[1],-moment[2],-moment[3]};
  der(absorbedEnergy)=sum(loads[:,7]);
  der(wingEnergy)=loads[4:5,7]+loads[16:17,7]+loads[26:27,7]+loads[28:29,7];
  der(tailEnergy)={loads[24,7],loads[25,7],loads[7,7]+loads[22,7]+loads[23,7]};
  when damage>=1 then
    crashTime=time;
  end when;
end AirframeContact;
