within Rumoca.Simulation.Systems;
model Render "The rendering stub: collects every Rendered entity for a viewer; computes nothing"
  parameter Integer nEntities(min=0) = 0 "Slots";
  parameter Integer maxLinks(min=0) = 0 "Link-pose capacity per slot";
  parameter Real scale[nEntities] = fill(1, nEntities) "Uniform display scale per slot";
  Core.RenderedSlot entities[nEntities](each maxLinks=maxLinks);
  // id, meshId and nLinks are Real here although the slots carry Integers: an FMI C build refuses
  // Integer array copies of the slots' Integers today (compiler issue 09). Values are whole numbers.
  output Real id[nEntities] "Entity ids, one per slot";
  output Real meshId[nEntities] "Mesh index per slot into the world manifest; 0 is a placeholder";
  output Real pose[nEntities,7] "Root poses {r1,r2,r3,qw,qx,qy,qz}, one row per slot";
  output Real nLinks[nEntities] "Active link rows per slot";
  output Real linkPose[nEntities,maxLinks,7] "Link poses per slot";
equation
  for i in 1:nEntities loop
    id[i] = entities[i].id;
    meshId[i] = entities[i].meshId;
    pose[i,:] = cat(1, entities[i].pose.r, entities[i].pose.q);
    nLinks[i] = entities[i].nLinks;
    linkPose[i,:,:] = entities[i].linkPose;
  end for;
end Render;
