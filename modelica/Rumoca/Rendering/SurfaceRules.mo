// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SurfaceRules "Bind names in imported scenery to surface and camera roles"
  record Match "Select names in a material, mesh, or both"
    parameter String source="mesh";
    parameter String pattern;
    parameter String flags="i";
  end Match;

  model Names "Name conventions in the authored airport and landscape meshes"
    parameter String sheltered="indoor|interior|floor|ceiling|cockpit|furniture|cabin|dashboard";
    parameter String hardscape="asphalt|paving|concrete|runway|taxiway|pavement|sidewalk|roadway|parking paint|fixtures and paint|residential approaches";
    parameter String soil="lawn|grass|terrain|ground|naip natural color";
    parameter String turf="lawn";
    parameter String turfMask="asphalt|concrete|residential approaches|pale paving|dark paving|foundation|shingles|metal|river surface|wabash|parking paint|myers pedestrian bridge|interior 12";
    parameter String rooftop="roof|shingles|metal";
    parameter String canopy="deciduous canopy|evergreen canopy|conifer canopy|aspen canopy|broadleaf|leaves|leaf sprays|needle sprays|needles|foliage";
    parameter String room="exterior|interior ";
    parameter Match pavement(source="material",pattern="asphalt");
    parameter Match terrain(pattern="terrain");
    parameter Match foliage(source="material",pattern="broadleaf|^tree-");
    parameter Match bark(source="material",pattern="^(Tree bark|Bark|Hickory and oak bark)$");
    parameter Match leaves(source="material",pattern="^(Leaves|Deciduous canopy|Midwest broadleaf [0-9]+)$");
    parameter Match markings(pattern="asphalt|paint");
    parameter Match shelter(pattern="water|wall|roof|hangar");
    parameter Match river(pattern="^Lafayette_water$",flags="");
    parameter Match scenery(source="both",pattern="canopy|tree-|roof-|wall-|trunk-|glass-");
  end Names;

  model Selection "Priority of overlapping material and mesh roles"
    input Real pavement,terrain,foliage,markings,shelter,river,scenery,bark,leaves;
    output Real detail "0 none, 1 pavement, 2 grass, 3 crown";
    output Real ground,visible,water,distant,coated;
    output Real treeMotion "Instanced trunk (1) or crown (2) for legacy scenes without glTF roles";
  equation
    detail=noEvent(if pavement>0 then 1 else if terrain>0 then 2 else if foliage>0 then 3 else 0);
    ground=noEvent(if terrain+markings>0 then 1 else 0);
    visible=noEvent(if ground+shelter>0 then 1 else 0);
    water=river;
    distant=scenery;
    coated=noEvent(if ground>0 or detail>2 then 1 else 0);
    treeMotion=bark+2*leaves;
  end Selection;
  annotation(Documentation(info="<html>
<p><code>Match</code> defaults to mesh names with case-insensitive matching. Select material
names explicitly when a surface role comes from the material shared by several meshes.</p>
</html>"));
end SurfaceRules;
