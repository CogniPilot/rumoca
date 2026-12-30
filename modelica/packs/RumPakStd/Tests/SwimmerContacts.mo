within RumPakStd.Tests;
model SwimmerContacts "Off-centre caudal strike, grounded torso and a swimmer in clear water"
  model SharkProbe
    extends RumPakStd.Entities.GreatWhite.System;
    output Real contact[9]=loads;
    output Real jointRate=plant.x[7];
  end SharkProbe;
  model WhaleProbe
    extends RumPakStd.Entities.Humpback.System;
    output Real contact[11]=loads;
  end WhaleProbe;
  model RayProbe
    extends RumPakStd.Entities.MantaRay.System;
    output Real portForce[3]=port.force,starboardForce[3]=starboard.force;
    output Real hinges[2]=plant.contactHinge;
  end RayProbe;
  inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=-3,waterHeight=0,
    nObstacles=2,obstacles=[-2.15,-.11,-1.45,.23,.15,.15,0;0,20.58,-1.24,.30,.16,.1,0]);
  SharkProbe shark(id=1,bodyId=1,spawn(positionENU={0,0,-1}));
  WhaleProbe whale(id=2,bodyId=2,spawn(positionENU={0,9,-2}));
  SharkProbe free(id=3,bodyId=3,spawn(positionENU={0,-9,-1}));
  RayProbe ray(id=4,bodyId=4,
    spawn(positionENU={0,18,-1},heading=Modelica.Constants.pi/2));
equation
  when initial() then
    assert(ray.portForce[3]>0 and ray.hinges[1]>0
      and max(abs(ray.starboardForce))<1e-8 and abs(ray.hinges[2])<1e-8,
      "A port tip strike must lift only the affected fin");
    assert(ray.body[5]>=2.58 and abs(ray.body[8]-4)<1e-9,
      "The ray must register the entire articulated span");
    assert(shark.contact[2]>0 and shark.contact[6]<0,
      "The port-facing side of the post must push the caudal link and load the joint");
    assert(whale.contact[2]>0 and whale.contact[11]<0,
      "The submerged torso must receive a compressive bed load");
    assert(max(abs(free.contact[1:6]))<1e-9 and free.contact[7]>0,
      "A clear-water swimmer must receive no reaction");
    assert(whale.body[4]>4 and shark.body[4]>2 and abs(shark.body[8]-1)<1e-9,
      "Broad phase omitted moving extremities or the entity id");
  end when;
  when time>=.04 then
    assert(shark.jointRate<free.jointRate-.01,"A side hit failed to change the joint rate");
    assert(whale.contact[11]>-.06,"The torso is still sinking into the bed");
  end when;
  annotation(experiment(StopTime=.05,Interval=.001,Tolerance=1e-7));
end SwimmerContacts;
