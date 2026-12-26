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
    inner Collision.Scene scene(k={1e4});
    MultiBodyLie.Parts.FixedTranslation stand(r={0,0,.019});
    Collision.WorldContacts contacts(nBodies=1,nShapes=1,size={{.02,0,0}},r={{.01,0,0}});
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
    inner Collision.Scene scene(nStatic=0,k={1e4});
    MultiBodyLie.Parts.Body a(m=.2,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
      r_0(start={0,0,0},each fixed=true),v_0(start={.5,0,0},each fixed=true),angles_fixed=true,w_0_fixed=true);
    MultiBodyLie.Parts.Body b(m=.3,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
      r_0(start={.1,.02,.01},each fixed=true),v_0(start={0,0,0},each fixed=true),angles_fixed=true,w_0_fixed=true,
      w_0_start={.3,-.2,.1});
    Collision.WorldContacts contacts(nBodies=2,nShapes=2,owner={1,2},size=[.03,0,0;.02,0,0]);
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
    inner Collision.Scene scene(nStatic=1,staticKind={Kind.Sphere},staticR=[.22,.10,0],staticSize=[.1,0,0],k={1e4});
    MultiBodyLie.Joints.Revolute joint(n={0,0,1},phi(start=0,fixed=true),w(start=0,fixed=true));
    MultiBodyLie.Parts.Body link(m=.12,r_CM={.09,0,0},I_11=1e-3,I_22=1e-3,I_33=1e-3);
    Collision.WorldContacts contacts(nBodies=2,nShapes=2,owner={1,2},r=[0,0,0;.14,0,0],
      size=[.131,0,0;.05,0,0],bodyPairs=[false,false;false,false]);
  equation
    connect(world.frame_b,joint.frame_a);
    connect(joint.frame_b,link.frame_a);
    connect(world.frame_b,contacts.frames[1]);
    connect(joint.frame_b,contacts.frames[2]);
    assert(max(abs(contacts.force[1,:]))<1e-12,"The adjacent root shape should receive no self-contact wrench");
    assert(time<.025 or joint.phi<-.025,"The contact moment did not turn the joint");
  end ArticulatedLink;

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
    Collision.BodyShapes shapes(n=2,entity=41,link=link,
      motion=if link==1 then Simulation.Robotics.Motion.Dynamic else Simulation.Robotics.Motion.Kinematic,
      size=[.10,0,0;.02,0,0],r=[0,0,.10;0,.3,0],v0=zeros(3));
  equation
    connect(world.frame_b,stand.frame_a);
    connect(stand.frame_b,shapes.frame_a);
  end Support;

  model DeclaredScene "Input to sim compose. Two links, two new obstacles and one world box"
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Collision.Scene scene(nStatic=0);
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

  model Suite
    EcsMobility mobility;
    PairTables pairs;
    SmoothingMargin margin;
    CapsuleBoxPair capsuleBox;
    PlaneLoads plane;
    RollingOnPlane rolling;
    OffCentreImpact impact;
    ArticulatedLink articulated;
    annotation(experiment(StopTime=.24,Interval=.001,Tolerance=1e-8));
  end Suite;
end WorldContactTests;
