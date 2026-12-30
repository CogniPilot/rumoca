// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model TerrainSystem "Unitree G1 with ECS contacts at the training model's sphere and capsule endpoints"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  import Collision=Rumoca.Simulation.Systems.Collision;
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=66,
    body=Collision.bodyBounds(sites,radii,bodyId));
  extends Rumoca.Simulation.Robotics.Body(rendered(final maxLinks=30));
protected
  Plant plant(initialPosition=cat(1,spawn.positionENU+Data.home[1:3],spawn.orientation,Data.home[8:36]),
    ground=stepHeight,final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]));
  Collision.TerrainQuery groundQuery(final nSites=nSites,sites=sites);
  discrete Real stepHeight[nSites](each start=0,each fixed=true) "Terrain under the contact sites just before each step";
  Real position[30,3],rotation[30,3,3];
  final parameter Real radii[66]={Data.radius[Data.pair[div(k+1,2),2]] for k in 1:66};
equation
  when sample(Data.stepSize,Data.stepSize) then
    stepHeight=pre(groundQuery.height);
  end when;
  (position,rotation)=Dynamics.poses(plant.position,Quat.to_DCM(Quat.normalize(plant.position[4:7])));
  for k in 1:33 loop
    sites[2*k-1,:]=position[Data.body[Data.pair[k,2]],:]+
      rotation[Data.body[Data.pair[k,2]],:,:]*Data.endpointA[Data.pair[k,2],:];
    sites[2*k,:]=position[Data.body[Data.pair[k,2]],:]+
      rotation[Data.body[Data.pair[k,2]],:,:]*Data.endpointB[Data.pair[k,2],:];
  end for;
  rendered.pose.r=position[1,:];
  rendered.pose.q=Quat.normalize(plant.position[4:7]);
  rendered.nLinks=30;
  rendered.linkPose=Rumoca.Simulation.Systems.Render.framePoses(position,rotation);
end TerrainSystem;
