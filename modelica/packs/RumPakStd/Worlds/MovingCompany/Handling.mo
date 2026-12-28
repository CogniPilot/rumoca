// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
model Handling "The movable carton and any contacting agent share one ECS collision system"
  import C = RumPakStd.Worlds.MovingCompany.CartonGeometry;
  import Kind = Rumoca.Collision.ShapeKind;
  parameter Integer nHands(min=0)=0 "Number of independently moving hand frames";
  parameter Integer handLink[nHands]=1:nHands;
  parameter Kind handKind[nHands]=fill(Kind.Capsule,nHands);
  parameter Real handR[nHands,3]=zeros(nHands,3);
  parameter Real handT[nHands,3,3]=fill(C.axes,nHands);
  parameter Real handSize[nHands,3]=fill({.007,.01,0},nHands);
  final parameter Real shapes[C.count,6]=C.shapes(world.cartonSize);
  inner World world(collision(
    nBodies=1+nHands,entity=cat(1,{1},fill(2,nHands)),link=cat(1,{0},handLink),
    nShapes=C.count+nHands,nGroups=4,collides=C.mask,
    owner=cat(1,fill(1,C.count),{i+1 for i in 1:nHands}),
    kind=cat(1,C.kind,handKind),
    group=cat(1,C.group,fill(4,nHands)),
    r=cat(1,shapes[:,1:3],handR),T=cat(1,fill(C.axes,C.count),handT),
    size=cat(1,shapes[:,4:6],handSize),
    fixed(n=1,kind={Kind.Plane},T={C.axes}),d={12}));
  Carton carton(id=1,g=world.g,mass=world.cartonMass,p_start=world.cartonCenter,
    q_start={cos(world.yaw/2),0,0,sin(world.yaw/2)},
    ixx=world.inertia[1],iyy=world.inertia[2],izz=world.inertia[3]);
protected
  Rumoca.Simulation.Robotics.ShellPort hands[nHands];
equation
  connect(carton.shell,world.contactFrames[1]);
  for i in 1:nHands loop
    connect(hands[i],world.contactFrames[1+i]);
  end for;
end Handling;
