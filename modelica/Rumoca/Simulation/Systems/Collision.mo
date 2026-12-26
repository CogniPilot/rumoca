within Rumoca.Simulation.Systems;
model Collision "World contact service for fixed scenery and moving frames"
  import Kind = Rumoca.Collision.ShapeKind;
  parameter Integer nBoxes(min=0)=0;
  parameter Real boxes[nBoxes,7]=zeros(nBoxes,7) "Fixed box centers, half extents and yaw in ENU";
  parameter Integer boxEntity[nBoxes](each min=0)={i for i in 1:nBoxes};
  parameter Integer boxShape[nBoxes](each min=1)=fill(1,nBoxes);
  Robotics.FixedBatch fixed "StaticShapes assembled alongside the world's obstacle boxes";
  extends RigidContacts(
    nStatic=nBoxes+fixed.n,staticKind=cat(1,fill(Kind.Box,nBoxes),fixed.kind),
    staticR=cat(1,boxes[:,1:3],fixed.r),staticSize=cat(1,boxes[:,4:6],fixed.size),
    staticT=cat(1,{worldToBox(boxes[i,7]) for i in 1:nBoxes},fixed.T),
    staticEntity=cat(1,boxEntity,fixed.entity),staticShape=cat(1,boxShape,fixed.shape),
    staticMaterial=cat(1,fill(1,nBoxes),fixed.material),staticGroup=cat(1,fill(1,nBoxes),fixed.group));

  function worldToBox "ENU axes to box axes"
    input Real yaw(unit="rad");
    output Real rotation[3,3];
  algorithm
    rotation:=[cos(yaw),sin(yaw),0; -sin(yaw),cos(yaw),0; 0,0,1];
  end worldToBox;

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
end Collision;
