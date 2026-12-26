within RumPakStd.Worlds.Ocean;
model Collision "Ocean world collision system for registered vessel shells and solid obstacles"
  extends Rumoca.Simulation.Systems.Collision;
  parameter Integer nShells(min=0)=0,nSites(min=0)=0,nHulls(min=0)=0,nHullVertices(min=0)=0,nHullFaces(min=0)=0;
  parameter Real sites[nShells,nSites,4]=zeros(nShells,nSites,4)
    "Body position and damping weight per terrain and dock sample";
  parameter Real hulls[nShells,nHulls,nHullVertices,3]=zeros(nShells,nHulls,nHullVertices,3)
    "Hull mesh vertices for obstacle contact, in body coordinates";
  parameter Integer hullFaces[nHullFaces,3]=fill(0,nHullFaces,3);
  final parameter Real siteRadius[nShells]={if nSites>0 then
    sqrt(max({sites[s,i,1:3]*sites[s,i,1:3] for i in 1:nSites})) else 0 for s in 1:nShells};
  final parameter Real hullRadius[nShells]={if nHulls>0 then
    sqrt(max({hulls[s,i,j,:]*hulls[s,i,j,:] for i in 1:nHulls,j in 1:nHullVertices})) else 0 for s in 1:nShells};
  parameter Integer nIslandStructures(min=0)=0,nIslandTrunks(min=0)=0;
  input Real islandStructures[nIslandStructures,13]=zeros(nIslandStructures,13)
    "World solid panels, four upper corners followed by downward thickness";
  input Real islandTrunks[nIslandTrunks,7]=zeros(nIslandTrunks,7)
    "World trunk capsules, two endpoints followed by radius";
  Rumoca.Simulation.Robotics.ShellSlot shells[nShells];
  Rumoca.Simulation.Robotics.ObstacleBoxesSlot obstacles(nBoxes=18);
equation
  for s in 1:nShells loop
    shells[s].wrench=noEvent(if nHulls>0 then
      if min(shells[s].position[1:2]-obstacles.planarBounds[1,:])>=-hullRadius[s]-1e-9 and
         max(shells[s].position[1:2]-obstacles.planarBounds[2,:])<=hullRadius[s]+1e-9 then
        Harbor.meshObstacleLoad(shells[s].position,shells[s].rotation,shells[s].velocity,shells[s].spin,
          hulls[s,:,:,:],hullFaces,obstacles.boxes,obstacles.velocities,hullRadius[s])
      else zeros(6)
      elseif nSites>0 then Harbor.staticLoad(shells[s].position,shells[s].rotation,shells[s].velocity,
        shells[s].spin,sites[s,:,:],obstacles.boxes,siteRadius[s])
      else zeros(6));
  end for;
end Collision;
