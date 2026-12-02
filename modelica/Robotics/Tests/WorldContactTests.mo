within Robotics.Tests;
package WorldContactTests "Collision world assembly, masks, broad phase and applied wrenches"
  import Robotics.MultiBodyLie.Collision;
  import Kind=Robotics.MultiBodyLie.Collision.ShapeKind;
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

  model PlaneLoads "A supported frame receives the ground reaction through its world contact connector"
    inner Robotics.MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Collision.Scene scene(k={1e4});
    Robotics.MultiBodyLie.Parts.FixedTranslation stand(r={0,0,.019});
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
    inner Robotics.MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Collision.Scene scene(nStatic=0,k={1e4});
    Robotics.MultiBodyLie.Parts.Body a(m=.2,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
      r_0(start={0,0,0},each fixed=true),v_0(start={.5,0,0},each fixed=true),angles_fixed=true,w_0_fixed=true);
    Robotics.MultiBodyLie.Parts.Body b(m=.3,I_11=inertia[1],I_22=inertia[2],I_33=inertia[3],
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
    inner Robotics.MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Collision.Scene scene(nStatic=1,staticKind={Kind.Sphere},staticR=[.22,.10,0],staticSize=[.1,0,0],k={1e4});
    Robotics.MultiBodyLie.Joints.Revolute joint(n={0,0,1},phi(start=0,fixed=true),w(start=0,fixed=true));
    Robotics.MultiBodyLie.Parts.Body link(m=.12,r_CM={.09,0,0},I_11=1e-3,I_22=1e-3,I_33=1e-3);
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

  model Suite
    PairTables pairs;
    SmoothingMargin margin;
    CapsuleBoxPair capsuleBox;
    PlaneLoads plane;
    OffCentreImpact impact;
    ArticulatedLink articulated;
    annotation(experiment(StopTime=.24,Interval=.001,Tolerance=1e-8));
  end Suite;
end WorldContactTests;
