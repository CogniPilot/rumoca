// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Systems;
model SurfaceProbes "World collision witnesses and surface velocities for a group of spheres"
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  parameter Integer nProbes(min=1);
  parameter Integer nObstacles(min=0)=world.collision.nSolids;
  parameter Real bodyId;
  parameter Real radii[nProbes](each unit="m");
  parameter Real lookAhead(unit="m")=0 "Search for nearby supports at a sampled exchange";
  input Real position[3] "Body origin in ENU";
  input Real centres[nProbes,3] "World positions of the collision probes";
  input Real boxes[nObstacles,7]=world.collision.solids;
  output Real witnesses[nProbes,7]=contacts.witnesses;
  output Real supportVelocity[nProbes,3]=contacts.supportVelocity;
  output Real gap[nProbes]=witnesses[:,1];
  output Real body[8]=Collision.bodyBounds(centres,radii,bodyId);
protected
  final parameter Boolean normals=world.collision.hasTerrainSurface;
  Real offsets[nProbes,3]={centres[i,:]-position for i in 1:nProbes};
  Real radius=noEvent(max({sqrt(offsets[i,:]*offsets[i,:])+radii[i] for i in 1:nProbes}));
  Collision.TerrainQuery ground(final nSites=nProbes,final enabled=not normals,sites=centres);
  Real surface[nProbes,4]=if normals then world.terrainSurface(centres,position,radius,time,world.terrainData)
    else {{0,0,1,centres[i,3]-ground.height[i]} for i in 1:nProbes};
  SurfaceContacts contacts(final nProbes=nProbes,final nObstacles=nObstacles,
    position=position,offsets=offsets,radii=radii,enclosure=radius,lookAhead=lookAhead,
    terrain=centres[:,3]-surface[:,4],terrainNormals=surface[:,1:3],boxes=boxes,
    boxVelocity=cat(1,world.collision.solidVelocities,zeros(nObstacles-world.collision.nSolids,3)));
  annotation(Documentation(info="<html>
<h4>Querying the world</h4>
<p>Specify the world coordinates of the probe centres and their radii in metres. The world supplies terrain and obstacle geometry. Increase <code>lookAhead</code> to include nearby supports when exchanging contact data at discrete times.</p>
<p>The system returns contact geometry and surface velocity for each sphere. Use <a href=\"modelica://Rumoca.Simulation.Systems.ProbeContacts\">ProbeContacts</a> when you also need a compliant force at each probe.</p>
</html>"));
end SurfaceProbes;
