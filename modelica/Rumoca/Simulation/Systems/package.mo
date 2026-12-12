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
end Systems;
