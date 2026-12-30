// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model GroundCover "Local material evidence from aerial survey RGB"
  input Real red "sRGB byte value";
  input Real green "sRGB byte value";
  input Real blue "sRGB byte value";
  output Real vegetation "Green or dormant turf";
  output Real concrete "Light paving";
  output Real confidence "Reduce the weight of deep shadow and colourful objects";

  model BuiltArea "Neighbourhood contribution of a building to the urban sound map"
    input Real area, height, distance;
    output Real score;
  protected
    Real d, mass;
  equation
    d = max(0, distance-0.35*sqrt(area));
    mass = min(1,area/3500)*(0.45+min(1.2,max(0,(height-5)/8)));
    score = mass*max(0,1-(d/150)^2)^2;
  end BuiltArea;

  model StreetSound "Distance offset modelling less traffic on narrower local roads"
    input Real kind "RoadSurvey.Section road class";
    input Real halfWidth "Paved half width in metres";
    output Real setback "Additional metres to the equivalent main road";
  protected
    Real local;
  equation
    local = noEvent(if kind<0.5 then 0 elseif kind<1.5 then 9
              elseif kind<2.5 then 56 elseif kind<3.5 then 88 else 24);
    setback = max(0,local-6*max(0,halfWidth-4.5));
  end StreetSound;

  model Urbanity "Blend sparse residential blocks, clustered buildings and roads"
    input Real built, majorDistance;
    output Real urban;
  protected
    Real density, traffic;
  equation
    density = min(1,max(0,(built-0.26)/1.65));
    traffic = 0.65*max(0,1-majorDistance/105)^2;
    urban = 1-(1-traffic)*(1-density*density*(3-2*density));
  end Urbanity;

  model Context "Vegetation, concrete or asphalt at one terrain vertex"
    input Real grass,slab,weight "Confidence-weighted evidence from adjacent pixels";
    input Real broadGrass,broadSlab,broadWeight;
    input Real farGrass,farSlab,farWeight;
    input Real lawnBuffer,parking;
    output Real surface "Lawn 0, pale paving 1, dark paving 2";
  protected
    Real wide,total,turf,pale;
  equation
    wide = noEvent(if weight+0.65*broadWeight<0.65 then 1.3 else 0);
    total = weight+0.65*broadWeight+wide*farWeight;
    turf = grass+0.65*broadGrass+wide*farGrass;
    pale = slab+0.65*broadSlab+wide*farSlab;
    // The mapped road and walking surfaces already have their own mesh.
    // Keep their photographic footprint out of adjacent lawns.
    surface = noEvent(if parking>0.5 then 2
                      elseif lawnBuffer>0.5 or total<0.08 or turf>=0.35*total then 0
                      elseif pale>=0.58*total then 1 else 2);
  end Context;

  model Buffer "Land cover under reconstructed features, in ground metres"
    input Real halfRoad,walk,houseHeight,houseWidth,houseDepth,crown,bus,length,curb;
    output Real verge,yard,tree,halfBay,halfLength;
  equation
    verge = halfRoad+walk+noEvent(if halfRoad>=6.5 and walk<0.1 then 4.3 else 1.9);
    // Low-rise dwellings have their own mapped drives and path meshes.
    // Cover eaves, gaps between houses, and the shadows beyond tree crowns.
    yard = noEvent(if houseHeight<=12 and max(houseWidth,houseDepth)<33
                      and houseWidth*houseDepth<490 then 7.5 else 0);
    tree = max(2.6,min(6.8,1.25*crown+0.8));
    halfBay = noEvent(if curb>0.5 then 0 elseif bus>0.5 then 3.5 else 2.95);
    halfLength = length/2+noEvent(if bus>0.5 then 1.8 else 1.25);
  end Buffer;

  model Island "Remove small connected pavement remnants after masking the survey"
    input Real surface,area,perimeter,grassEdges,darkEdges,parking;
    output Real replacement;
  protected
    Real narrow;
  equation
    narrow = noEvent(if area<1200 and 2*area<5.2*perimeter then 1 else 0);
    replacement = noEvent(if parking>0.5 or surface<0.5 then surface
                    elseif area<280 or narrow>0.5 then
                      (if darkEdges>grassEdges then 2 else 0)
                    else surface);
  end Island;

  model Lot "Ground footprint required for a paved lot beyond the drive and street meshes"
    input Real cellSize;
    output Real radius;
  equation
    // Require about ten metres of continuous pavement. Explicitly occupied
    // bays remain paved even if a tree or a shadow cuts across the lot.
    radius = 4.8/cellSize;
  end Lot;

  model Blend "Signed material boundaries from a separable triangular filter"
    input Real grass,pale,parking;
    output Real lawnEdge,pavingEdge;
  equation
    lawnEdge = noEvent(if parking>0.5 then min(-0.15,grass-0.415) else grass-0.415);
    pavingEdge = noEvent(if parking>0.5 then min(-0.15,pale-0.52) else pale-0.52);
  end Blend;

  model Lawn "Feather the turf overlay within a few metres of the mapped boundary"
    input Real adjacent "Fraction of immediately adjacent cells that are grassy";
    input Real coverage "Grass fraction within two planting cells";
    output Real opacity;
    output Real lift "Metres over bare terrain, below paths, streets and water";
  protected
    Real blend;
  equation
    blend=max(0,min(1,(coverage-0.45)/0.55));
    opacity=noEvent(if adjacent<1 then 0 else blend*blend*(3-2*blend));
    lift = 0.018;
  end Lawn;

  model Texture "Ground-locked repeat coordinates and gentle seasonal colour variation"
    input Real east,south;
    output Real u,v,r,g,b;
  protected
    Real season;
  equation
    season = sin(0.13*east+0.31*south)*cos(0.52*east-0.17*south);
    g = 0.91+0.08*season+0.06*cos(0.07*east-0.083*south);
    r = g+0.04*season;
    b = g-0.04*season;
    u = (0.8*east+0.6*south)/3;
    v = (-0.6*east+0.8*south)/3;
  end Texture;
protected
  Real intensity;
  Real greenExcess;
  Real oddColor;
equation
  intensity = 0.25*red + 0.55*green + 0.20*blue;
  greenExcess = (1.85*green - 0.95*red - 0.9*blue)/max(40,intensity);
  vegetation = min(1,max(0,(greenExcess-0.073)*8))
             * min(1,max(0,(190-intensity)/38));
  concrete = min(1,max(0,(intensity-137)/43));
  oddColor = max(red-green,blue-green);
  confidence = min(1,max(0,(intensity-35)/48))
             * min(1,max(0,(27-oddColor)/16));
  annotation(Documentation(info="<html>
<p>Estimate relative evidence for a grassy or paved surface below a
survey pixel. Intensities are display-encoded sRGB. The caller combines
neighbouring estimates to complete ambiguous areas before extracting
material boundaries. This colour heuristic is calibrated for the Indiana
pilot and does not measure surface friction or legal parking.</p>
</html>"));
end GroundCover;
