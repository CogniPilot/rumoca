within RumPakStd.Tests;
model CameraMounts "One commanded RDD2 carrying three independently calibrated depth cameras"
  extends Entities.Rdd2.Test.CommandedDrone(drone(id=1));
  Entities.RealSenseD415.Plant narrow(id=2, offset={0.1,0.1,0});
  Entities.RealSenseD435.Plant slam(id=3, offset={0.1,0,0});
  Entities.RealSenseD457.Plant wide(id=4, offset={0.1,-0.1,0});
  Rumoca.Simulation.Systems.Render sensors(nEntities=3);
equation
  connect(drone.rendered,narrow.mount);
  connect(drone.rendered,slam.mount);
  connect(drone.rendered,wide.mount);
  connect(narrow.rendered,sensors.entities[1]);
  connect(slam.rendered,sensors.entities[2]);
  connect(wide.rendered,sensors.entities[3]);
  assert(slam.depth.width==Rumoca.Vision.Sensors.D435ImageProfile.width and
    slam.depth.height==Rumoca.Vision.Sensors.D435ImageProfile.height,"Mismatched SLAM resolution");
  assert(abs(sum((wide.rightPosition-wide.depth.position).^2)-0.095^2)<1e-8,"Stereo separation changed");
  assert(narrow.depthK[1]>wide.depthK[1],"Narrow depth camera should have a longer focal length");
end CameraMounts;
