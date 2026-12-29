within Rumoca.Simulation.Systems;
model Render "The rendering stub: collects every Rendered entity for a viewer; computes nothing"
  parameter Integer nEntities(min=0) = 0 "Slots";
  parameter Integer maxLinks(min=0) = 0 "Link-pose capacity per slot";
  parameter Real scale[nEntities] = fill(1, nEntities) "Uniform display scale per slot";
  input Real present[nEntities](each min=0,each max=1)=fill(1,nEntities) "Inactive slots publish a zero id";
  Core.RenderedSlot entities[nEntities](each maxLinks=maxLinks);
  // id, meshId and nLinks are Real here although the slots carry Integers: an FMI C build refuses
  // Integer array copies of the slots' Integers today (compiler issue 09). Values are whole numbers.
  output Real id[nEntities] "Entity ids, one per slot";
  output Real meshId[nEntities] "Mesh index per slot into the world manifest; 0 is a placeholder";
  output Real pose[nEntities,7] "Root poses {r1,r2,r3,qw,qx,qy,qz}, one row per slot";
  output Real nLinks[nEntities] "Active link rows per slot";
  output Real linkPose[nEntities,maxLinks,7] "Link poses per slot";
  function framePoses "Convert the body frame arrays to the rendered pose layout"
    input Real bodyPosition[:,3];
    input Real bodyRotation[size(bodyPosition,1),3,3];
    output Real linkPose[size(bodyPosition,1),7];
  algorithm
    linkPose := zeros(size(bodyPosition,1),7);
    for i in 1:size(bodyPosition,1) loop
      linkPose[i,:] := cat(1,bodyPosition[i,:],Rumoca.LieGroups.SO3.Quat.from_DCM(bodyRotation[i,:,:]));
    end for;
    annotation(Inline=false);
  end framePoses;
equation
  for i in 1:nEntities loop
    id[i] = if present[i]>.5 then entities[i].id else 0;
    meshId[i] = entities[i].meshId;
    pose[i,:] = cat(1, entities[i].pose.r, entities[i].pose.q);
    nLinks[i] = entities[i].nLinks;
    linkPose[i,:,:] = entities[i].linkPose;
  end for;
  annotation(Documentation(info="<html>
<h4>Publishing a frame</h4>
<p>Connect each entity’s <a href=\"modelica://Rumoca.Simulation.Core.RenderedPort\">Rendered port</a> to a slot in <code>entities</code>. Set <code>nEntities</code> to the number of slots and <code>maxLinks</code> to the link capacity per slot.</p>
<p>The viewer reads one root pose per slot as a position and a scalar-first quaternion. It uses the first <code>nLinks</code> rows for articulated parts. Mesh identifiers refer to the world manifest. A zero mesh identifier selects a placeholder.</p>
</html>"));
end Render;
