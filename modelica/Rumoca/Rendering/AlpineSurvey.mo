// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package AlpineSurvey "Subalpine forest, lakes and high terrain"
  model Stand "Infer stand composition from canopy reflectance, slope exposure and altitude"
    input Real east,north,elevation,normalY,normalSouth,red,green,blue,draw,variation,age;
    output Real species "0 clearing, 1 aspen, 2 lodgepole pine, 3 spruce or fir";
    output Real radius,height;
  protected
    Real vegetation,wood,relief,timber,patch,cold,grove,aspen,pine,density;
  equation
    vegetation = min(1,max(0,(green-red+2)/13))*min(1,max(0,(green-blue+1)/13));
    wood = min(1,max(0,(155-green)/55))*max(vegetation,0.32*min(1,max(0,(74-green)/35)));
    relief = min(1,max(0,(normalY-0.64)/0.24));
    patch = 0.5+0.25*sin(0.034*east+0.013*north)+0.25*sin(0.009*east-0.025*north);
    timber = min(1,max(0,(3500-elevation+80*patch)/175));
    cold = min(1,max(0,(elevation-2820)/420-0.42*normalSouth));
    grove = min(1,max(0,3*(patch-0.46)));
    aspen = (1-cold)*grove*min(0.77,max(0,(green-68)/88));
    pine = (1-aspen)*(0.75-0.65*cold);
    density = wood*timber*relief*(0.36+0.59*patch);
    species = noEvent(if draw>density then 0 elseif variation<aspen then 1
      elseif variation<aspen+pine then 2 else 3);
    height = (0.53+0.47*age)*(0.37+0.63*timber)*
      noEvent(if species<1.5 then 15.5 elseif species<2.5 then 20.5 else 22.5);
    radius = min(4.9,height*noEvent(if species<1.5 then 0.219 elseif species<2.5 then 0.133 else 0.162));
  end Stand;

  model Basin "Level water across each mapped shoreline and recess terrain just below the surface"
    input Real surface,terrain,shore "Signed shoreline distance, negative in water";
    output Real ground,red,green,blue,roughness,shelter;
  protected
    Real t,edge;
  equation
    t = min(1,max(0,(shore-4)/18));
    edge = surface+min(0.55,max(-1.3,0.095*shore-0.28));
    ground = edge+(terrain-edge)*t*t*(3-2*t);
    red = 0.018;
    green = 0.087;
    blue = 0.102;
    roughness = 0.17;
    shelter = 0.975;
  end Basin;

  model Ridge "Extend the local grid into a coarser regional survey at the horizon"
    input Real fraction,halfSize,reach,localZ,remoteZ;
    output Real distance,height;
  protected
    Real t;
  equation
    distance = (reach-halfSize)*fraction*(0.135+0.865*fraction);
    t = min(1,max(0,distance/145));
    height = localZ+(remoteZ-localZ)*t*t*(3-2*t);
  end Ridge;

  model Relief "Symmetric reconstruction and Sobel slopes from a geographic DEM neighbourhood"
    input Real middle,west,east,north,south,nw,ne,sw,se,spacing;
    output Real height,nx,ny,nz;
  protected
    Real x,z;
  equation
    height = (4*middle+2*(west+east+north+south)+nw+ne+sw+se)/16;
    x = (2*(west-east)+nw+sw-ne-se)/(8*spacing);
    z = (2*(north-south)+nw+ne-sw-se)/(8*spacing);
    ny = 1/sqrt(1+x*x+z*z);
    nx = x*ny;
    nz = z*ny;
  end Relief;
  annotation(Documentation(info="<html>
<p><code>Stand</code> combines the relative strengths of the red, green and blue survey
channels with elevation and the vertical component of the terrain normal. Its tree mix is an
inference from those samples, so a green patch alone cannot identify a species.</p>
</html>"));
end AlpineSurvey;
