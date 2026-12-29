// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SurfaceRules "Bind names in imported scenery to surface and camera roles"
  record Match "Select names in a material, mesh, or both"
    parameter String source="mesh";
    parameter String pattern;
    parameter String flags="i";
  end Match;

  model Names "Name conventions in the authored airport and landscape meshes"
    parameter Match pavement(source="material",pattern="asphalt");
    parameter Match terrain(pattern="terrain");
    parameter Match foliage(source="material",pattern="broadleaf|^tree-");
    parameter Match markings(pattern="asphalt|paint");
    parameter Match shelter(pattern="water|wall|roof|hangar");
    parameter Match river(pattern="^Lafayette_water$",flags="");
    parameter Match scenery(source="both",pattern="canopy|tree-|roof-|wall-|trunk-|glass-");
  end Names;

  model Selection "Priority of overlapping material and mesh roles"
    input Real pavement,terrain,foliage,markings,shelter,river,scenery;
    output Real detail "0 none, 1 pavement, 2 grass, 3 crown";
    output Real ground,visible,water,distant,coated;
  equation
    detail=noEvent(if pavement>0 then 1 else if terrain>0 then 2 else if foliage>0 then 3 else 0);
    ground=noEvent(if terrain+markings>0 then 1 else 0);
    visible=noEvent(if ground+shelter>0 then 1 else 0);
    water=river;
    distant=scenery;
    coated=noEvent(if ground>0 or detail>2 then 1 else 0);
  end Selection;
end SurfaceRules;
