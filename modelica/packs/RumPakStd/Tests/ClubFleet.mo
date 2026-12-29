// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model ClubFleet "Check connected identities, a staggered start and reciprocal loads"
  inner Rumoca.Simulation.Robotics.UniformWorld world(windENU={4.6,1.9,0},floorHeight=-12,waterHeight=0);
  Worlds.Ocean.Harbor.ClubFleet fleet(count=if time<.1 then 0 elseif time<1 then 1 else 2,
    own=zeros(9),ownTilt=zeros(2),committee=[1,-42,-6.5,-1.57,0,0,0,0,3],
    ends=[-27,-46;-42,-9],marks=[-27,-46;-220,-102;-63,-225],level=zeros(3,3),
    drift=zeros(3,2),rates=zeros(3,3),start=1.5,wireStiffness=40000,wireDamping=1400);
  function checkPair
    output Boolean pass;
  protected
    Real a[7]={0,0,0,0,.4,0,0},b[7]={0,2.17,0,0,-.4,0,0};
    Real f[3],g[3],hit[1],other[1];
  algorithm
    (f,hit):=Rumoca.Marine.Sailing.HullContact.contactWrench(a,{{6,b[1],b[2],b[3],b[4],b[5],b[6],b[7],1}},1,zeros(2),zeros(1,2),4);
    (g,other):=Rumoca.Marine.Sailing.HullContact.contactWrench(b,{{5,a[1],a[2],a[3],a[4],a[5],a[6],a[7],1}},1,zeros(2),zeros(1,2),5);
    assert(hit[1]>1 and other[1]>1 and f[2]<0,"Broadside contact must separate the boats");
    assert(max(abs(f[1:2]+g[1:2]))<1e-6 and abs(f[3]+g[3]-b[2]*g[1])<1e-6,
      "The paired hull loads must preserve horizontal and angular momentum");
    pass:=true;
  end checkPair;
initial algorithm
  assert(checkPair(),"Paired fleet contact");
equation
  when time>=.06 then
    assert(max(fleet.render.id)<.5 and max(fleet.vessels[:,1])<.5,"Unoccupied race slots are hidden and cannot collide");
  end when;
  when time>=.9 then
    assert(abs(fleet.render.id[1]-4)<.5 and fleet.render.id[2]<.5 and
      abs(fleet.render.pose[2,2]+33)<1e-6,"Only the selected competitor joins the race");
  end when;
  when time>=2.95 then
    assert(abs(fleet.render.id[2]-5)<.5 and min(fleet.status)>1.5 and
      fleet.render.pose[1,2]< -18.2 and fleet.render.pose[2,2]< -33.1,
      "Each skipper receives the signal and moves its own hull");
  end when;
  annotation(experiment(StopTime=3,Interval=.01));
end ClubFleet;
