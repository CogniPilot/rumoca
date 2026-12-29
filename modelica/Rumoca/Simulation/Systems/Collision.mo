within Rumoca.Simulation.Systems;
model Collision "World contact service for fixed scenery and moving frames"
  import Kind = Rumoca.Collision.ShapeKind;
  parameter Boolean terrainUsesData=true "Terrain callbacks read the world's field snapshot" annotation(Evaluate=true);
  parameter Boolean hasTerrainBatch=false "A terrain source can supply all points together" annotation(Evaluate=true);

  parameter Boolean hasTerrainSurface=false "Terrain supplies signed gaps and normals for bounded queries" annotation(Evaluate=true);

  model TerrainQuery "One collision terrain query per group of sampling sites"
    outer Rumoca.Simulation.Robotics.EarthWorld world;
    parameter Integer nSites(min=0) "A disabled query may have no sites";
    parameter Boolean enabled=true annotation(Evaluate=true);
    input Real sites[nSites,3](each unit="m");
    output Real height[nSites](each unit="m");
  equation
    height=if not enabled then zeros(nSites) elseif world.collision.hasTerrainBatch then world.terrainSamples(sites,time,world.terrainData)
      else {world.terrain(sites[i,:],time,world.terrainData) for i in 1:nSites};
  end TerrainQuery;

  parameter Integer nPanels(min=0)=0,nCapsules(min=0)=0;
  input Real panels[nPanels,13]=zeros(nPanels,13) "Four upper corners and downward thickness, ENU";
  input Real capsules[nCapsules,7]=zeros(nCapsules,7) "Segment endpoints and radius, ENU";
  parameter Integer nBoxes(min=0)=0;
  parameter Real boxes[nBoxes,7]=zeros(nBoxes,7) "Fixed box centers, half extents and yaw in ENU";
  final parameter Integer nSolids=nBoxes+nMoving;
  Real solids[nSolids,7]=cat(1,boxes,moving.boxes) "Fixed boxes followed by kinematic boxes";
  Real solidVelocities[nSolids,3]=cat(1,zeros(nBoxes,3),moving.velocities) "Same row order as solids, ENU m/s";
  parameter Integer boxEntity[nBoxes](each min=0)={i for i in 1:nBoxes};
  parameter Integer boxShape[nBoxes](each min=1)=fill(1,nBoxes);
  Robotics.FixedBatch fixed "StaticShapes assembled alongside the world's obstacle boxes";
  extends RigidContacts(
    nStatic=nBoxes+fixed.n,staticKind=cat(1,fill(Kind.Box,nBoxes),fixed.kind),
    staticR=cat(1,boxes[:,1:3],fixed.r),staticSize=cat(1,boxes[:,4:6],fixed.size),
    staticT=cat(1,{worldToBox(boxes[i,7]) for i in 1:nBoxes},fixed.T),
    staticEntity=cat(1,boxEntity,fixed.entity),staticShape=cat(1,boxShape,fixed.shape),
    staticMaterial=cat(1,fill(1,nBoxes),fixed.material),staticGroup=cat(1,fill(1,nBoxes),fixed.group));

  function sectionSites "Eight skin samples per elliptical cross section, in local FLU coordinates"
    input Real sections[:,4] "Axial station, vertical centre, half beam and half height";
    input Real damping;
    input Boolean spanwise=false "Sections normal to port for fins and wings";
    output Real sites[8*size(sections,1),4];
  protected
    Real a;
  algorithm
    for i in 1:size(sections,1) loop
      for j in 1:8 loop
        a:=(j-1)*Modelica.Constants.pi/4;
        sites[8*(i-1)+j,:]:={if spanwise then sections[i,3]*sin(a) else sections[i,1],
          if spanwise then sections[i,1] else sections[i,3]*sin(a),sections[i,2]-sections[i,4]*cos(a),damping};
      end for;
    end for;
  end sectionSites;

  function aggregateBounds "Enclose the axis-aligned bounds of one entity's moving links"
    input Real rows[:,8];
    input Real owner;
    output Real body[8];
  protected
    Real lower[3],upper[3];
  algorithm
    assert(size(rows,1)>0,"An aggregate needs a link");
    for i in 1:3 loop
      lower[i]:=min(rows[:,i]-rows[:,i+3]);
      upper[i]:=max(rows[:,i]+rows[:,i+3]);
    end for;
    body:=cat(1,0.5*(lower+upper),0.5*(upper-lower),{0,owner});
  end aggregateBounds;

  function bodyBounds "One ENU broad-phase box enclosing all the owner's spheres"
    input Real centres[:,3];
    input Real radii[size(centres,1)];
    input Real owner;
    output Real body[8];
  protected
    Real lower[3],upper[3];
  algorithm
    assert(size(centres,1)>0,"Body bounds need at least one sphere");
    for i in 1:3 loop
      lower[i]:=min(centres[:,i]-radii);
      upper[i]:=max(centres[:,i]+radii);
    end for;
    body:=cat(1,0.5*(lower+upper),0.5*(upper-lower),{0,owner});
  end bodyBounds;

  parameter Integer nEntities(min=0)=0;
  Robotics.CollidableSlot bodies[nEntities](each maxContacts=max(nEntities - 1, 0))
    "Row k of entity i is its contact with entity k, skipping itself";
protected
  function sphereContact "Contact row of sphere a against sphere b"
    input Real a[4] "{e, n, u, radius}";
    input Real b[4];
    output Real row[7] "{point on b's surface; unit normal from b toward a; gap}";
  protected
    Real d[3], dist, normal[3];
  algorithm
    d := a[1:3] - b[1:3];
    dist := sqrt(d*d);
    normal := d/max(dist, 1e-12);
    row := cat(1, b[1:3] + b[4]*normal, normal, {dist - a[4] - b[4]});
  end sphereContact;
equation
  for i in 1:nEntities loop
    bodies[i].nContacts = nEntities - 1;
    for k in 1:nEntities - 1 loop
      bodies[i].contacts[k, :] = sphereContact(bodies[i].sphere, bodies[k + (if k >= i then 1 else 0)].sphere);
    end for;
  end for;
  annotation(Documentation(info="<html>
<h4>Registering the scene</h4>
<p>The world combines fixed boxes with moving boxes, panels and capsules. A <code>TerrainQuery</code> can request the ground height for several sites at once when the world supplies a batch sampler.</p>
<p>Connect a <a href=\"modelica://Rumoca.Simulation.Robotics.CollidablePort\">Collidable port</a> for each sphere. Each body gets one row per other sphere in registration order, skipping itself. The row gives the point on the other sphere, the normal toward this body and the signed gap in metres. A negative gap means the spheres overlap.</p>
</html>"));
end Collision;
