within RumPakStd.Tests;
model LidarReturns "A moving sensor observes a turned box, the ground and clear sky"
  inner Rumoca.Simulation.Robotics.UniformWorld world(nObstacles=2,
    obstacles=[9,0,1,1,1,1,0;5,0,1,1,2,1,Modelica.Constants.pi/2]);
  Rumoca.Simulation.Core.RenderedPort base;
  Entities.LivoxMid360.Plant lidar(id=2,azimuths=4,elevation={0,-7,52},offset={0,0,1});
  RumPakStd.Systems.RangeReturns scene(nRays=lidar.nRays,directions=lidar.directions);
equation
  base.id=1;
  base.meshId=0;
  base.nLinks=0;
  base.pose.r={time,0,0};
  base.pose.q={1,0,0,0};
  connect(base,lidar.mount);
  connect(lidar.sensed,scene.sensor);
  assert(time<=0.001 or abs(lidar.ranges[1]-(3-scene.stamp))<1e-6,"Closest rotated box or acquisition time");
  assert(time<=0.001 or abs(lidar.ranges[7]*sin(7*Modelica.Constants.pi/180)-1)<1e-6,"Ground return");
  assert(lidar.ranges[2]==0 and lidar.ranges[11]==0,"Clear rays");
  annotation(experiment(StopTime=0.25,Interval=0.025));
end LidarReturns;
