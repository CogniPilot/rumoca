within Rumoca.Rendering;
package RayMaterial "Surface and water response at a ray intersection"
  model RayTint "Texture, instance color and a decal covering part of the surface"
    input Real materialR,materialG,materialB,baseR,baseG,baseB,baseA,tintR,tintG,tintB,
      inkR,inkG,inkB,coverage,opacity;
    output Real red,green,blue,alpha;
  equation
    red = (1-coverage)*materialR*baseR*tintR + coverage*inkR;
    green = (1-coverage)*materialG*baseG*tintG + coverage*inkG;
    blue = (1-coverage)*materialB*baseB*tintB + coverage*inkB;
    alpha = noEvent(if opacity<0 then 1 else baseA*opacity);
  end RayTint;

  model RayExposure "Daylight, direct irradiance and offset for a secondary shadow ray"
    input Real sunUp,daylight,placed,diffuse,distance_m;
    output Real day,direct,bias;
  protected
    Real twilight;
  equation
    twilight = max(0,min(1,(sunUp+0.13)/0.24));
    day = noEvent(if placed>0 then daylight else twilight^2*(3-2*twilight));
    direct = diffuse*day;
    bias = max(0.0002,distance_m*0.000003);
  end RayExposure;

  model RayIrradiance "Sky fill, direct light and local lamps"
    input Real day,moon,direct,sunR,sunG,sunB,lampR,lampG,lampB;
    output Real red,green,blue;
  protected
    Real night;
  equation
    night = (1-day)*(0.13+0.87*moon);
    red = 0.012*night+0.52*day+0.64*direct*sunR+lampR;
    green = 0.017*night+0.52*day+0.64*direct*sunG+lampG;
    blue = 0.028*night+0.52*day+0.64*direct*sunB+lampB;
  end RayIrradiance;

  model RaySubmerged "Ambient surface illumination and direct solar contribution below water"
    input Real day,moon,solar,waterLevel,altitude;
    output Real fill,direct,depth;
  equation
    fill = (0.012+0.028*moon)*(1-day)+day;
    direct = 0.55*solar;
    depth = max(0,waterLevel-altitude);
  end RaySubmerged;

  model RayWaterBody "Background seen through the surface in the absence of a nearer submerged object"
    input Real shallows,day,moon,sunUp;
    output Real red,green,blue;
  protected
    Real twilight,lit,strength;
  equation
    twilight = max(0,min(1,(sunUp+0.12)/0.22));
    lit = twilight^2*(3-2*twilight);
    strength = day^2*((0.13+0.87*moon)*(1-lit)+lit);
    red = (0.015+0.060*shallows)*strength;
    green = (0.095+0.175*shallows)*strength;
    blue = (0.17+0.10*shallows)*strength;
  end RayWaterBody;

  model RayWaterLight "Fresnel blend, breaking foam and bubbles at the visible surface"
    input Real wetR,wetG,wetB,mirrorR,mirrorG,mirrorB,fresnel,day,foam,
      bubbleR,bubbleG,bubbleB,coverage;
    output Real red,green,blue;
  protected
    Real transmission,reflection,breaking;
  equation
    transmission = (1-fresnel)*(1-foam)*(1-coverage);
    reflection = fresnel*(1-foam)*(1-coverage);
    breaking = foam*day^2*(1-coverage);
    red = wetR*transmission+mirrorR*reflection+0.62*breaking+bubbleR*coverage;
    green = wetG*transmission+mirrorG*reflection+0.73*breaking+bubbleG*coverage;
    blue = wetB*transmission+mirrorB*reflection+0.76*breaking+bubbleB*coverage;
  end RayWaterLight;

  model RayDepth "Camera depth for later transparent passes"
    input Real nearM,farM,depthM;
    output Real depth;
  equation
    depth = max(0,min(1,nearM*(farM-depthM)/(depthM*(farM-nearM))));
  end RayDepth;

  model RayNormal "Unfold the two signed octahedral normal coordinates"
    input Real codeX,codeY;
    output Real x,y,z;
  protected
    Real u,v;
  equation
    u = codeX/2047.5-1;
    v = codeY/2047.5-1;
    z = 1-abs(u)-abs(v);
    x = noEvent(if z>=0 then u else if u>=0 then 1-abs(v) else abs(v)-1);
    y = noEvent(if z>=0 then v else if v>=0 then 1-abs(u) else abs(u)-1);
  end RayNormal;
  annotation(Documentation(info="<html>
<p>At a surface hit, combine texture, instance color and decal with <code>RayTint</code>.
Inspect <code>RayExposure</code> separately when daylight changes the brightness of the same
material.</p>
</html>"));
end RayMaterial;
