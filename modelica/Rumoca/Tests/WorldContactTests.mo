within Rumoca.Tests;
package WorldContactTests "Collision world assembly, masks, broad phase and applied wrenches"
  import Rumoca.MultiBodyLie.Collision;
  import Kind=Rumoca.MultiBodyLie.Collision.ShapeKind;
  constant Real identityRows[9]={1,0,0,0,1,0,0,0,1};

  model PairTables "One moving pair, one stationary finite contact, and excluded pairs"
    parameter Real origins[5,3]=[0,0,1;.4,.04,1;100,100,5;0,0,1;.4,.04,1];
    parameter Real rotations[5,9]=fill(identityRows,5);
    parameter Real velocities[5,3]=[.4,.2,0;-.1,0,0;0,0,0;0,0,0;0,0,0];
    parameter Real spins[5,3]=[0,0,.2;0,.1,0;0,0,0;0,0,0;0,0,0];
    parameter Boolean groups[2,2]=[true,false;false,true];
    parameter Boolean bodies[5,5]={{i==j or i<>4 and j<>4 for j in 1:5} for i in 1:5};
    Real force[5,3],torque[5,3],fa[3],ta[3],fb[3],tb[3];
    Real queries;
  equation
    (force,torque,queries)=Collision.worldWrenches(origins,rotations,velocities,spins,
      fill(Kind.Sphere,6),{1,2,3,4,4,5},zeros(6,3),fill(identity(3),6),fill({.25,0,0},6),
      ones(6),{1,1,1,1,1,2},{Kind.Plane,Kind.Sphere},[0,0,0;100.3,100,5],fill(identity(3),2),
      [0,0,0;.25,0,0],{1,1},{1,1},{1e4},{.5},{.4},{1e-4},{.01},groups,bodies);
    (fa,ta,fb,tb)=Collision.bodiesWrench(origins[1,:],identity(3),spins[1,:],velocities[1,:],
      {Kind.Sphere},zeros(1,3),fill(identity(3),1),[.25,0,0],{1},{1},
      origins[2,:],identity(3),spins[2,:],velocities[2,:],
      {Kind.Sphere},zeros(1,3),fill(identity(3),1),[.25,0,0],{1},{1},
      {1e4},{.5},{.4},{1e-4},{.01},groups);
    assert(abs(queries-2)<1e-12,"Only one moving pair and one moving/static pair should reach geometry");
    assert(force[1,1]<-100 and force[3,1]<-100,"Expected simultaneous finite-shape contacts");
    assert(max(abs(force[1,:]-fa))+max(abs(torque[1,:]-ta))<1e-10,"World first body differs from BodyPair");
    assert(max(abs(force[2,:]-fb))+max(abs(torque[2,:]-tb))<1e-10,"World second body differs from BodyPair");
    assert(max(abs(force[4:5,:]))+max(abs(torque[4:5,:]))<1e-12,"Masked bodies or shape groups received contact");
  end PairTables;

  model SmoothingMargin "Broad phase preserves the force at a nominally separated contact within the smoothing margin"
    Real force[2,3],torque[2,3];
    Real queries;
  equation
    (force,torque,queries)=Collision.worldWrenches([0,0,0;.505,0,0],fill(identityRows,2),zeros(2,3),zeros(2,3),
      {Kind.Sphere,Kind.Sphere},{1,2},zeros(2,3),fill(identity(3),2),fill({.25,0,0},2),{1,1},{1,1},
      fill(Kind.Plane,0),zeros(0,3),zeros(0,3,3),zeros(0,3),fill(1,0),fill(1,0),
      {1e4},{.5},{.4},{.001},{.01},fill(true,1,1),fill(true,2,2));
    assert(abs(queries-1)<1e-12 and force[2,1]>.05 and abs(force[1,1]+force[2,1])<1e-12,
      "The finite broad phase removed a live smoothed contact");
  end SmoothingMargin;

  model CapsuleBoxPair "Shared capsule-box dispatch supplies a balanced world contact"
    Real force[2,3],torque[2,3],queries;
  equation
    (force,torque,queries)=Collision.worldWrenches([0,.279,0;0,0,0],fill(identityRows,2),zeros(2,3),zeros(2,3),
      {Kind.Capsule,Kind.Box},{1,2},zeros(2,3),fill(identity(3),2),[.10,.18,0;.2,.2,.2],{1,1},{1,1},
      fill(Kind.Plane,0),zeros(0,3),zeros(0,3,3),zeros(0,3),fill(1,0),fill(1,0),
      {1e4},{.5},{.4},{.0001},{.01},fill(true,1,1),fill(true,2,2));
    assert(abs(queries-1)<1e-12 and abs(force[1,2]-210)<.01 and max(abs(force[1,:]+force[2,:]))<1e-10,
      "The shared capsule-box witness did not apply a balanced world contact");
  end CapsuleBoxPair;

  model RollingOnPlane "A compliant normal displacement must not induce slip at the rolling radius"
    Real force[1,3], torque[1,3], queries;
  equation
    (force,torque,queries)=Collision.worldWrenches([0,0,.099],{identityRows},[1,0,0],[0,10,0],
      {Kind.Sphere},{1},zeros(1,3),{identity(3)},[.1,0,0],{1},{1},
      {Kind.Plane},zeros(1,3),{identity(3)},zeros(1,3),{1},{1},
      {1e4},{.5},{.8},{.0001},{.01},fill(true,1,1),fill(true,0,0));
    assert(queries==1 and force[1,3]>9.9,"The sphere must carry a normal load");
    assert(abs(force[1,1])<1e-9 and max(abs(torque))<1e-9,
      "Rolling without slip generated a tangential reaction, Fx="+String(force[1,1]));
  end RollingOnPlane;

  model PlaneLoads "A supported frame receives the ground reaction through its world contact connector"
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Simulation.Robotics.Scene scene(k={1e4});
    MultiBodyLie.Parts.FixedTranslation stand(r={0,0,.019});
    Simulation.Robotics.WorldContacts contacts(nBodies=1,nShapes=1,size={{.02,0,0}},r={{.01,0,0}});
  equation
    connect(world.frame_b,stand.frame_a);
    connect(stand.frame_b,contacts.frames[1]);
    assert(abs(contacts.evaluatedPairs-1)<1e-12 and abs(contacts.force[1,3]-10)<.001,
      "Ground reaction did not reach the contact frame (queries="+String(contacts.evaluatedPairs)+", Fz="+String(contacts.force[1,3])+")");
    assert(abs(contacts.torque[1,2]+.1)<.00001,"Ground reaction must retain the offset moment arm");
    assert(abs(stand.frame_b.f[3]-contacts.force[1,3])<1e-9,"Contact force did not reach the fixed translation");
  end PlaneLoads;

  model OffCentreImpact "Two connected free bodies exchange linear and angular momentum once"
    parameter Real inertia[3]={1e-4,2e-4,1.5e-4};
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Simulation.Robotics.Scene scene(nStatic=0,k={1e4});
    MultiBodyLie.Parts.Body a(m=.2,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
      r_0(start={0,0,0},each fixed=true),v_0(start={.5,0,0},each fixed=true),angles_fixed=true,w_0_fixed=true);
    MultiBodyLie.Parts.Body b(m=.3,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
      r_0(start={.1,.02,.01},each fixed=true),v_0(start={0,0,0},each fixed=true),angles_fixed=true,w_0_fixed=true,
      w_0_start={.3,-.2,.1});
    Simulation.Robotics.WorldContacts contacts(nBodies=2,nShapes=2,owner={1,2},size=[.03,0,0;.02,0,0]);
    Real momentum[3],angularMomentum[3];
  equation
    connect(a.frame_a,contacts.frames[1]);
    connect(b.frame_a,contacts.frames[2]);
    momentum=.2*a.v_0+.3*b.v_0;
    angularMomentum=.2*cross(a.r_0,a.v_0)+.3*cross(b.r_0,b.v_0)
      +transpose(a.frame_a.R.T)*(inertia.*a.frame_a.R.w)+transpose(b.frame_a.R.T)*(inertia.*b.frame_a.R.w);
    assert(max(abs(momentum-{.1,0,0}))<1e-8,"World contact changed total momentum");
    assert(max(abs(angularMomentum-inertia.*{.3,-.2,.1}))<1e-6,"World contact changed total angular momentum");
    assert(time<.19 or b.v_0[1]>.1 and (b.r_0-a.r_0)*(b.v_0-a.v_0)>0,"The two bodies did not collide and separate");
  end OffCentreImpact;

  model ArticulatedLink "A masked adjacent link still receives torque from a world obstacle"
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Simulation.Robotics.Scene scene(nStatic=1,staticKind={Kind.Sphere},staticR=[.22,.10,0],staticSize=[.1,0,0],k={1e4});
    MultiBodyLie.Joints.Revolute joint(n={0,0,1},phi(start=0,fixed=true),w(start=0,fixed=true));
    MultiBodyLie.Parts.Body link(m=.12,r_CM={.09,0,0},I_11=1e-3,I_22=1e-3,I_33=1e-3);
    Simulation.Robotics.WorldContacts contacts(nBodies=2,nShapes=2,owner={1,2},r=[0,0,0;.14,0,0],
      size=[.131,0,0;.05,0,0],bodyPairs=[false,false;false,false]);
  equation
    connect(world.frame_b,joint.frame_a);
    connect(joint.frame_b,link.frame_a);
    connect(world.frame_b,contacts.frames[1]);
    connect(joint.frame_b,contacts.frames[2]);
    assert(max(abs(contacts.force[1,:]))<1e-12,"The adjacent root shape should receive no self-contact wrench");
    assert(time<.025 or joint.phi<-.025,"The contact moment did not turn the joint");
  end ArticulatedLink;

  model MovingSupport "The prescribed box enters the rigid and sampled queries exactly once"
    inner Simulation.Robotics.UniformWorld world(floorHeight=-1,collision(nMoving=1,moving(boxes=lift.boxes,velocities=lift.velocities),nBodies=1,nShapes=1,
      k={1e4},d={.5},size={{.1,0,0}}));
    Simulation.Robotics.ObstacleBoxesPort lift(nBoxes=1);
    Simulation.Robotics.ShellPort sphere;
    Simulation.Systems.ShellContacts shell(sites=[0,0,-.1,100],
      frame(position=sphere.position,rotation=identity(3),velocity=zeros(3),spin=zeros(3)));
  equation
    connect(sphere,world.contactFrames[1]);
    sphere.position={0,0,.19};
    sphere.rotation=identity(3);
    sphere.velocity=zeros(3);
    sphere.spin=zeros(3);
    lift.boxes=[0,0,0,1,1,.1,0];
    lift.velocities=[0,0,1];
    assert(abs(world.collision.evaluatedPairs-1)<1e-9,"Expected one moving support");
    assert(abs(sphere.wrench[3]-150)<.01,"Damping must use the support velocity");
    assert(shell.frame.wrench[3]>28,"A rising support must raise the shell force");
  end MovingSupport;

  model SupportSweep "Continuous and sampled loads from a translating, rotated support"
    inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=-1,
      collision(nMoving=1,moving(boxes=lift.boxes,velocities=lift.velocities)));
    Rumoca.Simulation.Robotics.ObstacleBoxesPort lift(nBoxes=1);
    parameter Real points[3,3]=[-.1,-.1,0;.1,-.1,0;0,.1,0];
    parameter Real period=1/60;
    Real x(start=-3,fixed=true);
    Rumoca.Simulation.Systems.ShellContacts hulls[2](
      each sites=[0,0,0,1],each meshes={points},each faces=[1,2,3],each terrainEnabled=false,
      contactStep={0,period},
      each frame(position={0,0,.08},rotation=identity(3),velocity=zeros(3),spin=zeros(3)));
    output Real instantaneous=hulls[1].frame.wrench[3],sampled=hulls[2].frame.wrench[3];
  equation
    der(x)=6;
    lift.boxes=[x,0,0,.55,.20,.1,.3];
    lift.velocities=[6,0,0];
    when sample(0,period) then
      assert(abs(instantaneous-sampled)<.01,"A sampled hit must match the continuous load at release");
      assert(abs(x)>.05 or sampled>50,"A centered collision cannot be culled");
      assert(abs(x)<1 or abs(sampled)<1e-10,"A separated support must release the shell");
    end when;
    annotation(__rumoca(Solver(FixedStep=0.008333333333333333)), experiment(Solver="fixed-step",StopTime=1,Interval=0.008333333333333333));
  end SupportSweep;

  model ProbeBroadPhase "The same probes pass over terrain and a moving support"
    Real progress(start=0, fixed=true);
    constant Real normal[3]={0.6,0,0.8};
    Simulation.Systems.SurfaceContacts probes(nProbes=2,nObstacles=1,lookAhead=.03,
      position={progress,0,.25},offsets=[0,0,-.05;0,0,.15],radii={.12,.16},enclosure=.4,
      terrain={.08,0},terrainNormals={normal,{0,0,1}},
      boxes=[0,0,.09,.45,.4,.045,0],boxVelocity=[0,0,.1]);
  equation
    der(progress)=1;
    when time>=.1 then
      assert(abs(probes.witnesses[1,1]+.055)<1e-10 and
        abs(probes.supportVelocity[1,3]-.1)<1e-10,
        "An overlapping moving box must supply the closest point and velocity");
    end when;
    when time>=2 then
      assert(abs(probes.witnesses[1,1])<1e-10 and abs(probes.witnesses[2,1]-.24)<1e-10 and
        max(abs(probes.witnesses[1,2:4]-normal))<1e-10 and
        max(abs(probes.witnesses[1,5:7]-({0,0,-.05}-.12*normal)))<1e-10 and
        max(abs(probes.supportVelocity))<1e-10,
        "After culling the box both probes must use the unpadded terrain witnesses");
    end when;
    annotation(experiment(StopTime=2.2,Interval=.02));
  end ProbeBroadPhase;

  model MovingWheels "The same sphere rides a moving deck or rests on a stationary plane"
    Real height=.19+.002*sin(10*time);
    Real climb=.02*cos(10*time);
    Simulation.Systems.CoupledSurfaceContacts deck(nProbes=1,nObstacles=1,
      position={3*time,0,height+.5*time},offsets=zeros(1,3),radii={.1},enclosure=.1,terrain={-3},
      boxes=[3*time,0,.5*time,1,1,.1,0],boxVelocity=[3,0,.5],axle=[0,1,0],
      rotation=identity(3),inertia=identity(6),speed={0,0,0,3,0,.5+climb},freeAcceleration=zeros(6));
    Simulation.Systems.CoupledSurfaceContacts plane(nProbes=1,
      position={0,0,height},offsets=zeros(1,3),radii={.1},enclosure=.1,terrain={.1},
      boxes=zeros(0,7),axle=[0,1,0],rotation=identity(3),inertia=identity(6),
      speed={0,0,0,0,0,climb},freeAcceleration=zeros(6));
  equation
    assert(abs(deck.normalLoad[1]-deck.acceleration[6])<1e-6,
      "Unit mass vertical acceleration must equal the sum of its normal multipliers");
    assert(abs(deck.rollingSpeed[1])<1e-9,"Wheels at rest on deck must not spin");
    assert(plane.normalLoad[1]>0 and abs(deck.normalLoad[1]-plane.normalLoad[1])<1e-7,
      "A uniform support translation changed the normal load from "+String(plane.normalLoad[1])+" to "+String(deck.normalLoad[1]));
  end MovingWheels;

  model PartialSupport "A single skid hits the lip of a translating platform between terrain queries"
    constant Real arms[2,3]=[-.3,0,0;.3,0,0];
    constant Real radii[2]={.05,.05};
    constant Real bodyVelocity[3]={2,0,.5};
    constant Real delay=.01;
    Real atExchange[3]={0,0,.17};
    Real now[3]=atExchange+delay*bodyVelocity-{0,0,.022};
    Simulation.Systems.SurfaceContacts predicted(nProbes=2, nObstacles=1,lookAhead=.03,
      position=atExchange,offsets=arms,radii=radii,enclosure=.35,terrain={-1,-1},
      boxes=[.3,0,0,.1,.1,.1,0],boxVelocity={bodyVelocity});
    Simulation.Systems.CoupledSurfaceContacts actual(nProbes=2,nObstacles=1,
      position=now,offsets=arms,radii=radii,enclosure=.35,terrain={-1,-1},
      boxes=[.32,0,.005,.1,.1,.1,0],boxVelocity={bodyVelocity},rotation=identity(3),inertia=identity(6),
      speed=cat(1,zeros(3),bodyVelocity),freeAcceleration={0,0,0,0,0,-9.81},step=.000625);
    Real planes[2,7], acceleration[6];
  equation
    for i in 1:2 loop
      planes[i,:]=cat(1,{(atExchange+arms[i,:])*predicted.witnesses[i,2:4]-predicted.witnesses[i,1]},
        predicted.witnesses[i,2:4],predicted.supportVelocity[i,:]);
    end for;
    acceleration=Simulation.Systems.CoupledSurfaceContacts.sampled(planes,arms,radii,now,identity(3),
      identity(6),cat(1,zeros(3),bodyVelocity),{0,0,0,0,0,-9.81},delay,.000625);
    assert(abs(predicted.witnesses[2,1]-.02)<1e-9 and predicted.witnesses[1,1]>1,
      "Search padding must find the approaching foot without inventing penetration");
    assert(abs(actual.normalLoad[1])<1e-9 and actual.normalLoad[2]>0 and acceleration[2]<0,
      "Only the overhanging skid must be free and the supported skid must induce pitch");
    assert(max(abs(acceleration-actual.acceleration))<1e-7,
      "The sampled moving contact differs from the direct world query");
  end PartialSupport;

  model EcsMobility "A parked body receives loads, a prescribed frame only supplies motion"
    import Motion=Rumoca.Simulation.Robotics.Motion;
    inner Rumoca.Simulation.Robotics.UniformWorld world(
      nObstacles=1,obstacles=[4.25,0,0,.19,.15,.2,0],
      collision(nBodies=3,entity={10,21,21},link={0,1,2},
        motion={Motion.Dynamic,Motion.Kinematic,Motion.Dynamic},
        nShapes=3,owner={1,2,3},size=fill({.25,0,0},3),
        r=[0,0,0;0,0,0;0,0,.1],boxEntity={42},boxShape={2}));
    Rumoca.Simulation.Robotics.ShellPort shell[3];
    parameter Real x[3]={0,.4,3.9};
  equation
    for i in 1:3 loop
      connect(shell[i],world.contactFrames[i]);
      shell[i].position={x[i],0,0};
      shell[i].rotation=identity(3);
      shell[i].velocity=zeros(3);
      shell[i].spin=zeros(3);
    end for;
    assert(world.collision.staticEntity[1]==42 and world.collision.staticShape[1]==2,
      "Static owner or local shape was lost");
    assert(abs(world.collision.evaluatedPairs-2)<1e-9,"Expected one prescribed and one scenery contact");
    assert(shell[1].wrench[1]<-100,"A stationary dynamic body must receive its reaction");
    assert(max(abs(shell[2].wrench))<1e-12,"A kinematic frame must not integrate a reaction");
    assert(shell[3].wrench[1]<-100 and shell[3].wrench[5]<-10,"The scenery load must include the offset moment");
  end EcsMobility;

  model Support "A compound collision shape on one link"
    outer MultiBodyLie.World world;
    parameter Integer link;
    MultiBodyLie.Parts.FixedTranslation stand(r={link-1,0,0});
    Simulation.Robotics.BodyShapes shapes(n=2,entity=41,link=link,
      motion=if link==1 then Simulation.Robotics.Motion.Dynamic else Simulation.Robotics.Motion.Kinematic,
      size=[.10,0,0;.02,0,0],r=[0,0,.10;0,.3,0],v0=zeros(3));
  equation
    connect(world.frame_b,stand.frame_a);
    connect(stand.frame_b,shapes.frame_a);
  end Support;

  model DeclaredScene "Input to sim compose. Two links, two new obstacles and one world box"
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Simulation.Robotics.Scene scene(nStatic=0);
    inner Simulation.Robotics.UniformWorld domain(nObstacles=1,obstacles=[8,0,1,.5,.5,.5,0]);
    Support foot[2](link={1,2});
    Support inactive(link=3) if false;
    Simulation.Robotics.StaticShapes rocks(n=2,entity={19,19},shape={1,2},
      size=[.10,0,0;.10,0,0],r=[.19,0,.10;1.19,0,.10]);
  equation
    if foot[1].shapes.useWorldContacts then
      assert(domain.collision.nBodies==2 and domain.collision.nShapes==4 and domain.collision.nStatic==3,
        "The scene must contain exactly the enabled shapes and the existing world obstacle");
      assert(abs(foot[1].shapes.f[1]+1000)<.01 and abs(foot[1].shapes.tau[2]+100)<.01,
        "The support must receive one offset reaction");
      assert(max(abs(foot[2].shapes.f))<1e-12,"A prescribed link cannot receive a reaction");
      assert(abs(foot[1].stand.frame_b.f[1]-foot[1].shapes.f[1])<1e-8,"The contact load must reach the multibody frame");
    end if;
  end DeclaredScene;

  model Survey
    extends Simulation.Robotics.EarthWorld(
      nData=1,collision(terrainUsesData=false),redeclare function terrain=height);
    function height
      extends Simulation.Core.Fields.ScalarField;
    algorithm
      assert(size(data,1)==0,"Survey is independent of the weather snapshot");
      value:=r[1]+2*r[2];
    end height;
  equation
    data={focus[3]+time};
  end Survey;

  model IndependentTerrain "An actor following the ground sets the focus of a dynamic world"
    inner Survey world(focus={time,2,ground.height[1]});
    Simulation.Systems.Collision.TerrainQuery ground(nSites=1,sites=[time,2,0]);
  equation
    assert(abs(ground.height[1]-4-time)<1e-9,"Ground height at a moving focus");
  end IndependentTerrain;

  model FieldFloor "Height-only terrain, wind and water sample one shared field"
    model Stations
      extends Simulation.Robotics.WindWaterSystem(final nSites=2,
        sites=[1,2,3;4,5,6],rendered(pose(q={1,0,0,0})));
      output Real drift[2,3]=water;
      output Real wind[2,3]=air;
    end Stations;
    inner Simulation.Robotics.UniformWorld world(floorHeight=-4,
      waterHeight=-2,currentENU={.4,0,0},weatherWind={time,2,0});
    Stations vessel;
    Real swell[2]=world.surfaceSamples([1,2,3;4,5,6],time,world.data);
    Simulation.Systems.Collision.TerrainQuery ground(nSites=2,sites=[1,2,3;4,5,6]);
    Simulation.Systems.ShellContacts hull(sites=[0,0,0,.5;.1,0,-.01,.5],
      frame(position={0,0,-4},rotation=identity(3),velocity=zeros(3),spin=zeros(3)));
  equation
    assert(max(abs(swell-vessel.surface))<1e-9,"Patch must use the same free surface");
    assert(max(abs(ground.height+fill(4,2)))<1e-9,"Floor must use the field provider");
    assert(abs(hull.terrainGap+.01)<1e-9 and hull.frame.wrench[3]>0,"The lower site must meet the floor");
    assert(abs(vessel.drift[1,1]-.4)<1e-9 and abs(vessel.surface[2]+2)<1e-9 and
      abs(vessel.wind[2,1]-time)<1e-9,"All stations must read the current world field");
  end FieldFloor;

  model Suite
    IndependentTerrain focus;
    FieldFloor field;
    EcsMobility mobility;
    MovingSupport lift;
    MovingWheels wheels;
    PartialSupport lip;
    PairTables pairs;
    SmoothingMargin margin;
    CapsuleBoxPair capsuleBox;
    PlaneLoads plane;
    RollingOnPlane rolling;
    OffCentreImpact impact;
    ArticulatedLink articulated;
    annotation(experiment(StopTime=.24,Interval=.001,Tolerance=1e-8));
  end Suite;
  annotation(Documentation(info="<html>
<p>Inspect
<a href=\"modelica://Rumoca.Tests.WorldContactTests.OffCentreImpact\">OffCentreImpact</a> for
conservation of linear and angular momentum during contact.
<a href=\"modelica://Rumoca.Tests.WorldContactTests.MovingWheels\">MovingWheels</a> checks
relative motion. A wheel resting on a deck that moves with it should have zero rolling
speed.</p>
</html>"));
end WorldContactTests;
