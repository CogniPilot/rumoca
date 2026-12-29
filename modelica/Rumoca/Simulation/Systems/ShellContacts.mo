within Rumoca.Simulation.Systems;
model ShellContacts "One sampled rigid shell against the scene's terrain, supports and peers"
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  parameter Real contactStep(unit="s",min=0)=0 "Hold the contact wrench for a sampled body, zero follows the continuous dynamics";
  parameter Real sites[:,4] "Local points and damping weights";
  parameter Boolean terrainEnabled=true "Disable the terrain reaction when a specialized manifold already supplies it";
  parameter Real meshes[:,:,:]=zeros(0,0,3) "Optional local triangle meshes for box contacts in place of the point quadrature";
  parameter Integer faces[:,3]=fill(0,0,3);
  parameter Real meshStiffness(unit="N/m",min=0)=50000 "Normal stiffness per mesh and box";
  parameter Real bodyId=0;
  parameter Integer nObstacles(min=0)=world.collision.nSolids;
  input Real present(min=0,max=1)=1 "Inactive shells have no witnesses or loads";
  input Real boxes[nObstacles,7]=world.collision.solids "Registered supports, then local scenery and peers";
  Rumoca.Simulation.Robotics.ShellSlot frame;
  output Real terrainGap=response[7] "Smallest sampled clearance, positive when terrain was culled";
  output Real body[8] "Box enclosing the surface and its owner id";
protected
  final parameter Integer n=size(sites,1);
  final parameter Real radius=sqrt(max({sites[i,1:3]*sites[i,1:3] for i in 1:n}));
  final parameter Real bounds[8]=Collision.bodyBounds(sites[:,1:3],zeros(n),bodyId);
  final parameter Boolean normals=terrainEnabled and world.collision.hasTerrainSurface;
  final parameter Boolean sampled=terrainEnabled and not normals annotation(Evaluate=true);
  final parameter Integer nPoints=if sampled then n else 0
    "Only a terrain provider without a normal query needs this second height sample";
  final parameter Boolean meshed=size(meshes,1)>0;
  final parameter Real meshRadius=if meshed then
    sqrt(max(0,max({meshes[i,j,:]*meshes[i,j,:] for i in 1:size(meshes,1),j in 1:size(meshes,2)}))) else 0;
  function transformSites "Transform the quadrature cloud together"
    input Real position[3],rotation[3,3],sites[:,4];
    output Real points[size(sites,1),3];
  algorithm
    for i in 1:size(sites,1) loop
      points[i,:]:=position+rotation*sites[i,1:3];
    end for;
  end transformSites;
  function contactResponse "Integrate transient surface samples and retain the closest gap"
    input Real position[3],rotation[3,3],velocity[3],spin[3],sites[:,4];
    input Real boxes[:,7],radius,boxVelocity[:,3],surface[size(sites,1),4];
    input Boolean sampleBoxes;
    output Real response[7] "Force and moment in ENU, then the signed terrain clearance";
  algorithm
    response[7]:=min(surface[:,4]);
    if sampleBoxes then
      response[1:6]:=Rumoca.Collision.sampledLoad(position,rotation,velocity,spin,sites,boxes,radius,boxVelocity,surface);
    else
      response[1:6]:=Rumoca.Collision.surfaceLoad(rotation,velocity,spin,sites,surface);
    end if;
    annotation(Inline=false);
  end contactResponse;
  Real points[nPoints,3]=if noEvent(present>0) then
    transformSites(frame.position,frame.rotation,sites[1:nPoints,:]) else zeros(nPoints,3);
  Collision.TerrainQuery ground(final nSites=nPoints,final enabled=sampled,sites=points);
  Real response[7],load[7],meshLoad[6];
  Real velocity[nObstacles,3]=cat(1,world.collision.solidVelocities,zeros(nObstacles-world.collision.nSolids,3))
    "Kinematic support motion followed by untracked peer velocities, ENU";
equation
  load=if noEvent(present<=0 or
    ((not terrainEnabled or (normals and world.surfaceClear(frame.position,radius,time,world.terrainData))) and
     (nObstacles==0 or meshed or not Rumoca.Collision.enclosingBoxCandidate(frame.position,boxes,radius)))) then
    {0,0,0,0,0,0,1} else noEvent(contactResponse(
    frame.position,frame.rotation,frame.velocity,frame.spin,sites,boxes,radius,velocity,
    if normals then world.terrainSurface(transformSites(frame.position,frame.rotation,sites),
      frame.position,radius,time,world.terrainData)
    else cat(1,{{0,0,1,points[i,3]-ground.height[i]} for i in 1:nPoints},fill({0,0,1,1},n-nPoints)),
    nObstacles>0 and not meshed));
  meshLoad=if nObstacles>0 and meshed and noEvent(present>0 and
    Rumoca.Collision.enclosingBoxCandidate(frame.position,boxes,meshRadius)) then
    noEvent(Rumoca.Collision.meshObstacleLoad(frame.position,frame.rotation,frame.velocity,
      frame.spin,meshes,faces,boxes,velocity,meshRadius,meshStiffness)) else zeros(6);
  if contactStep>0 then
    when sample(0,contactStep) then
      response=cat(1,load[1:6]+meshLoad,{load[7]});
    end when;
  else
    response=cat(1,load[1:6]+meshLoad,{load[7]});
  end if;
  frame.wrench=response[1:6];
  body=cat(1,frame.position+frame.rotation*bounds[1:3],abs(frame.rotation)*bounds[4:6],{0,bodyId});
  annotation(Documentation(info="<html>
<h4>Describing a shell</h4>
<p>Supply contact sites in the local frame. Each row of <code>sites</code> contains a position and a damping weight. The system compares the moving shell with terrain and other geometry in the world and returns a force and moment at the owner origin.</p>
<p>Set <code>present</code> to zero to deactivate the shell. Disable <code>terrainEnabled</code> when a separate contact model already supplies the terrain reaction, to avoid counting the same load twice.</p>
</html>"));
end ShellContacts;
