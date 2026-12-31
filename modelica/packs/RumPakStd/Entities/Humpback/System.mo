within RumPakStd.Entities.Humpback;
model System "Humpback with separate torso and fluke contact reactions"
  import Contacts=Rumoca.Simulation.Systems.SectionContacts;
  extends Rumoca.Simulation.Robotics.SeabedSystem(final nSites=1,
    body=Rumoca.Simulation.Systems.Collision.aggregateBounds({torso.body,tail.body},bodyId),
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));

  extends Rumoca.Simulation.Robotics.SwimmingCommands(patrol=1,sprint=1);
  output Real swimmingVelocity[3]=speed,musclePower=plant.musclePower;
  input Real breach(min=0,max=1)=0;
  output Real blowhole=plant.blowholeHeight;
  output Real thrust=plant.tailThrust;
  output Real front=motion.front,rear=motion.rear,fluke=motion.fluke;
  output Real port=motion.port,starboard=motion.starboard;
  extends Rumoca.Marine.Environment.SwimmerDisplacement(
    wakeStations=edges,wakeRadius=widths,wakeHeading=x[10],wakePitch=x[6],
    wakeForward=plant.u,wakeLateral=plant.v,wakeVolume={.5*plant.stations[:,3],.5*plant.stations[:,3]});
protected
  Motion.Articulation motion(torso=x[6],tail=x[8],feather=x[16],leftFin=x[17],rightFin=x[18]);
  final parameter Real edges[7]=cat(1,{1.5*plant.station[1]-.5*plant.station[2]},
    .5*(plant.station[1:5]+plant.station[2:6]),{1.5*plant.station[6]-.5*plant.station[5]});
  final parameter Real widths[7]=cat(1,{plant.radius[1]},
    .5*(plant.radius[1:5]+plant.radius[2:6]),{plant.radius[6]});
  discrete Real breachAt(start=-60,fixed=true);
  Plant plant(initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    surface=surface[1],current=water[1,1:2],bottomAhead=terrain[1],clock=time,
    boatLoad=zeros(3),pilot={1-patrol,.8*pitch,effort,if time-breachAt<30 then time-breachAt else -1},
      bankCommand=.8*bank-.7*turn,burst=sprint,strokeGain=max(0,min(1,effort+1)),
    directDrive=0,actuators=zeros(5),
    behaviorOffset=0,encounter=zeros(6),ground=loads);

  Real x[18]=plant.x;
  Real speed[3]=x[4]*torso.forward+x[15]*torso.port+{0,0,x[5]};
  Contacts torso(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile={{plant.station[i],0,plant.radius[i],plant.radius[i]} for i in 1:6},
    damping=3850,origin=x[1:3],speed=speed,angles={x[10],x[6],-x[12]},rates={x[11],x[7],-x[13]});
  Real toHinge[3]=plant.bx*torso.frame.rotation[:,1],fromTail[3]=plant.tx*tail.frame.rotation[:,1];
  Real tailOffset[3]=toHinge-fromTail;
  Contacts tail(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile=[1.25,0,.47,.5;0,0,.32,.38;-1.45,0,.23,.20;-1.90,0,1.65,.15],
    damping=1250,origin=x[1:3]+tailOffset,
    speed=speed+cross(torso.frame.spin,toHinge)-cross(tail.frame.spin,fromTail),
    angles={x[10],x[8],-x[12]},rates={x[11],x[9],-x[13]});
  Real moment[3]=torso.moment+tail.moment+cross(tailOffset,tail.force);
  Real loads[11]={torso.forward*torso.force,torso.force[3],-torso.port*torso.moment,
    torso.forward*tail.force,tail.force[3],-torso.port*tail.moment,
    torso.port*(torso.force+tail.force),moment[3],
    -torso.frame.rotation[:,1]*torso.moment-tail.frame.rotation[:,1]*tail.moment,
    0,min(torso.terrainGap,tail.terrainGap)};
equation
  when breach>.5 then
    breachAt=time;
  end when;
  sites[1,:]=x[1:3];
  rendered.pose.q=torso.orientation;
end System;
