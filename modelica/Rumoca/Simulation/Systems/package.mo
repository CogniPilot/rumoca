within Rumoca.Simulation;
package Systems "ECS Systems: models over Component connector arrays (roadmap P1a)"
  extends Modelica.Icons.Package;

  model Render "Collects every Rendered entity: one array over the entities' poses"
    parameter Integer nEntities(min=0) = 0 "Slots";
    parameter Integer maxLinks(min=0) = 0 "Link-pose capacity per slot";
    Interfaces.RenderedSlot entities[nEntities](each maxLinks=maxLinks);
    output Real poses[nEntities,7] "Root poses, one row per slot, for the renderer";
  equation
    for i in 1:nEntities loop
      poses[i,:] = cat(1, entities[i].pose.r, entities[i].pose.q);
    end for;
  end Render;
  model Altimetry "Height above the world's terrain for every Sensed altimeter"
    parameter Integer nSensors(min=0)=0;
    Interfaces.SensedSlot sensors[nSensors](each nTruth=1) "truth[1]: height above terrain [m]";
    outer Resources.World world;
  equation
    for i in 1:nSensors loop
      sensors[i].truth[1] = sensors[i].pose.r[3] - world.terrain(sensors[i].pose.r, time);
    end for;
  end Altimetry;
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

  model Collision "Pairwise sphere contacts among every Collidable entity"
    parameter Integer nEntities(min=0)=0;
    Interfaces.CollidableSlot bodies[nEntities](each maxContacts=max(nEntities - 1, 0))
      "Row k of entity i is its contact with entity k, skipping itself";
  equation
    for i in 1:nEntities loop
      bodies[i].nContacts = nEntities - 1;
      for k in 1:nEntities - 1 loop
        bodies[i].contacts[k, :] = sphereContact(bodies[i].sphere, bodies[k + (if k >= i then 1 else 0)].sphere);
      end for;
    end for;
  end Collision;
end Systems;
