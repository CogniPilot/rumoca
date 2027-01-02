within Rumoca.Rendering;
package WaterView "Ocean mesh placement and shading shared by the native and web cameras"
  model WaterHorizon "Colour of a deep water column beyond the finite surface mesh"
    input Real sunUp;
    output Real red, green, blue, opacity;
  protected
    WaterPixel pixel(skyRed=0, skyGreen=0, skyBlue=0, fresnel=1,
      lightCosine=0, sunUp=sunUp, eyeUp=-1, range_m=10000);
  equation
    red=pixel.red;
    green=pixel.green;
    blue=pixel.blue;
    opacity=pixel.opacity;
  end WaterHorizon;

  model WaterMesh "Map the six kilometre source plane to the moving patch"
    input Real localE,localN,eyeE,eyeN,spacing;
    output Real east,north,column,row,wakePixel;
  protected
    WaterGrid grid(eastUnit=localE/3000,northUnit=localN/3000,eyeEast=eyeE,eyeNorth=eyeN,
      period=32*spacing,count=32);
  equation
    east=grid.east;
    north=grid.north;
    column=grid.column;
    row=grid.row;
    wakePixel=.16;
  end WaterMesh;

  model WaterEmitter "Require a valid hull frame and a wet source before drawing spray"
    input Real flux,aheadE,aheadN;
    output Real visible;
  equation
    visible=if noEvent(flux>0 and aheadE*aheadE+aheadN*aheadN>=.5) then 1 else 0;
  end WaterEmitter;

  model WaterFootprint "Viewing direction and conservative filter width on the sea surface"
    input Real east,north,up,eyeE,eyeN,eyeU,deDx,dnDx,deDy,dnDy,clock_s,elapsed_s;
    output Real viewE,viewN,viewU,range_m,pixel,seconds;
  protected
    Real e,n,z,inverse;
  equation
    e=eyeE-east;
    n=eyeN-north;
    z=eyeU-up;
    range_m=sqrt(e*e+n*n+z*z);
    inverse=1/max(.00001,range_m);
    viewE=e*inverse;
    viewN=n*inverse;
    viewU=z*inverse;
    pixel=sqrt(max(deDx*deDx+dnDx*dnDx,deDy*deDy+dnDy*dnDy));
    seconds=if noEvent(clock_s>=0) then clock_s else elapsed_s;
  end WaterFootprint;

  model WaterReflection "Reflected light direction from the superposed swell, wake and filtered wind waves"
    input Real east,north,clock_s,windE,windN,range_m,deDx,dnDx,deDy,dnDy;
    input Real slopeE,slopeN,wakeE,wakeN,viewE,viewN,viewU,sunE,sunN,sunU;
    input Real currentE,currentN,bend,shelter "Surface current in m/s, eastward bend per square metre of northing and wind shelter";
    output Real rayE,rayN,rayU,fresnel,cosine,sunUp,u,v;
  protected
    Real inverseRay,inverseSun,exposed,turn;
    // Straighten the channel before advecting its short ripples. Applying
    // the same change of basis to pixel widths and gradients avoids a
    // growing shear in the texture after a long simulation.
    WaterFacets facets(east=east-bend*north*north-currentE*clock_s,north=north-currentN*clock_s,
      clock_s=clock_s*exposed,windEast=windE*exposed+2*currentE,windNorth=windN*exposed+2*currentN,
      range_m=range_m,deDx=deDx-turn*dnDx,dnDx=dnDx,deDy=deDy-turn*dnDy,dnDy=dnDy);
    WaterRay ray(eastSlope=slopeE+wakeE+facets.eastSlope,
      northSlope=slopeN+wakeN+facets.northSlope-turn*facets.eastSlope,
      eyeEast=viewE,eyeNorth=viewN,eyeUp=viewU);
    OceanDome.DomeAddress address(east=rayE,north=rayN,up=rayU);
  equation
    exposed=1-shelter;
    turn=2*bend*north;
    inverseRay=1/max(.00001,sqrt(ray.east*ray.east+ray.north*ray.north+ray.up*ray.up));
    inverseSun=1/max(.00001,sqrt(sunE*sunE+sunN*sunN+sunU*sunU));
    rayE=ray.east*inverseRay;
    rayN=ray.north*inverseRay;
    rayU=ray.up*inverseRay;
    u=address.u;
    v=address.v;
    fresnel=ray.fresnel;
    cosine=(rayE*sunE+rayN*sunN+rayU*sunU)*inverseSun;
    sunUp=sunU*inverseSun;
  end WaterReflection;

  model WaterAmbient "Analytic sky and opposite lunar direction when no sky texture is bound"
    input Real rayUp,sunUp,cosine,daylight;
    output Real red,green,blue;
  protected
    EarthSky sky(rayUp=rayUp,sunUp=sunUp,sunCosine=cosine,moonCosine=-cosine,moonlit=1-daylight);
  equation
    red=sky.red;
    green=sky.green;
    blue=sky.blue;
  end WaterAmbient;

  model WaterWash "Composite the aerated layer over the transparent water column"
    input Real east,north,seconds,aeration,pixel,sunUp,viewUp,baseR,baseG,baseB,baseAlpha;
    output Real red,green,blue,opacity;
  protected
    WaterBubbles bubbles(east=east,north=north,seconds=seconds,aeration=aeration,pixel=pixel,
      sunUp=sunUp,viewUp=viewUp);
    Real through;
  equation
    through=1-bubbles.opacity;
    red=through*baseR+bubbles.opacity*bubbles.red;
    green=through*baseG+bubbles.opacity*bubbles.green;
    blue=through*baseB+bubbles.opacity*bubbles.blue;
    opacity=through*baseAlpha+bubbles.opacity;
  end WaterWash;
  annotation(Documentation(info="<html>
<p><code>WaterMesh</code> places a finite six-kilometre source plane. Compare its far edge
with <code>WaterHorizon</code> at the same solar elevation when checking the transition to
distant water.</p>
</html>"));
end WaterView;
