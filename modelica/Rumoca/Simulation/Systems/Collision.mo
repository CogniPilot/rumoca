within Rumoca.Simulation.Systems;
model Collision "Pairwise sphere contacts among every Collidable entity"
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
