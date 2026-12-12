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
end Systems;
