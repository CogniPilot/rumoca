within RumPakStd.Tests;
model F16CanopyContact "An inverted airframe settles on its cockpit through the ECS surface query"
  import F16=RumPakStd.Entities.F16;
  import Quat=Rumoca.LieGroups.SO3.Quat;
  final constant Real tilt=0.36;
  final constant Real attitude[4]={0,cos(tilt/2),0,-sin(tilt/2)};
  final constant Real rotation[3,3]=Quat.to_DCM(attitude);
  final constant Real restingHeight=2.78*sin(tilt)+1.166*cos(tilt)+0.39;
  Real z(start=restingHeight-0.044,fixed=true);
  Real v(start=-1.2,fixed=true);
  Real velocityFLU[3]=transpose(rotation)*{0,0,v};
  F16.AirframeContact airframe(position={0,0,z},orientation=attitude,
    velocity={velocityFLU[1],-velocityFLU[2],-velocityFLU[3]},spin=zeros(3),
    terrain=zeros(F16.Rig.airframeProbeCount));
  Rumoca.Simulation.Systems.SurfaceContacts collision(final nProbes=F16.Rig.airframeProbeCount,
    position={0,0,z},offsets=airframe.probeOffset,radii=airframe.probeRadius,
    enclosure=airframe.boundsRadius,terrain=zeros(F16.Rig.airframeProbeCount),boxes=fill(0,0,7));
  Real forceENU[3]=rotation*{airframe.wrench[1],-airframe.wrench[2],-airframe.wrench[3]};
  Real gap[F16.Rig.airframeProbeCount];
equation
  gap=collision.witnesses[:,1];
  der(z)=v;
  der(v)=forceENU[3]/9300-9.80665;
  when initial() then
    assert(gap[9]<0 and min(gap[1:8])>0.04,"The canopy must contact the ground before the fuselage probes");
    assert(forceENU[3]>1000,"A canopy contact must apply a ground reaction");
  end when;
  when terminal() then
    assert(abs(z-restingHeight)<0.09 and abs(v)<0.05,"The inverted airframe must settle on the cockpit envelope");
  end when;
  annotation(experiment(StopTime=4,Interval=0.01,Tolerance=1e-8));
end F16CanopyContact;
