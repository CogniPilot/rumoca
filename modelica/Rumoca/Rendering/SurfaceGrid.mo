within Rumoca.Rendering;
package SurfaceGrid "Nested water tiles, foam coverage and refracted illumination"
  model TileVertex "Match an outer tile edge to the next coarser grid"
    input Real x,y,eyeE,eyeN,spacing,extent;
    output Real east,north;
  protected
    Real e,n,period,blend;
    SurfaceDetail.Ramp seam(value=max(abs(e-eyeE),abs(n-eyeN)),lower=0.70*extent,
      upper=max(0.70*extent+1e-6,extent-2*spacing));
  equation
    e=noEvent(floor(eyeE/spacing))*spacing+x;
    n=noEvent(floor(eyeN/spacing))*spacing+y;
    period=2*spacing;
    blend=noEvent(if extent<=0 then 0 else seam.fraction);
    east=e-blend*(e-period*noEvent(floor(e/period)));
    north=n-blend*(n-period*noEvent(floor(n/period)));
  end TileVertex;

  model LaceGrain "World coordinates of the foam texture"
    input Real east,north;
    output Real u,v;
  equation
    u=0.37*east;
    v=0.37*north;
  end LaceGrain;

  model LaceNetwork "Domain warp from the foam grain"
    input Real u,v,g,b;
    output Real x,y;
  equation
    x=1.4*u+0.08*g;
    y=1.4*v+0.08*b;
  end LaceNetwork;

  model LaceCoverage "Irregular holes in the foam sheet"
    input Real grain,network,strength;
    output Real coverage;
  protected
    SurfaceDetail.Ramp patches(value=0.38*grain+0.62*network+0.26*strength,lower=0.38,upper=0.68);
  equation
    coverage=strength*(0.19+0.81*patches.fraction);
  end LaceCoverage;

  model BreakerResidue "Foam left by the previous swell crest in shallow water"
    input Real east,north,originE,originN,depth,windSpeed,amplitude,offset,waveE,waveN;
    output Real x,y,residue;
  protected
    OceanMesh.SwellPhase swell(east=east,north=north,originEast=originE,originNorth=originN,
      phase=offset,kx=waveE,ky=waveN);
    Real elapsed,wash;
    SurfaceDetail.Ramp action(value=amplitude,lower=0,upper=0.32);
    SurfaceDetail.Ramp rise(value=elapsed,lower=0.06,upper=0.76);
    SurfaceDetail.Ramp fade(value=elapsed,lower=0.88,upper=2.70);
    SurfaceDetail.Ramp band(value=depth,lower=0.035,upper=0.42+0.52*action.fraction);
    SurfaceDetail.Ramp wind(value=windSpeed,lower=1,upper=8);
  equation
    elapsed=atan2(cos(swell.angle),sin(swell.angle));
    wash=rise.fraction*(1-fade.fraction);
    residue=(1-band.fraction)*wash*(0.45+0.22*action.fraction+0.1*wind.fraction);
    x=originE+((east-originE)-0.18*sin(swell.angle)*0.5);
    y=originN+((north-originN)-0.18*sin(swell.angle)*0.86);
  end BreakerResidue;

  model LightSample "Locate the incoming ray in the moving whitecap atlas"
    input Real east,north,patchE,patchN,width,curvature;
    output Real u,v,lod;
  protected
    Whitecap.PatchUV patch(east=east-patchE,north=north-patchN,width=width,curvature=curvature);
  equation
    u=patch.u;
    v=patch.v;
    lod=1;
  end LightSample;

  model RefractedEntry "Trace light back to the swell and local whitecap slopes"
    input Real east,north,originE,originN,depth,amplitude,offset,waveE,waveN;
    input Real u,v,scale,slopeE,slopeN;
    output Real x,y;
  protected
    OceanMesh.SwellPhase swell(east=east,north=north,originEast=originE,originNorth=originN,
      phase=offset,kx=waveE,ky=waveN);
    SurfaceDetail.Ramp falloff(value=sqrt((u-0.5)^2+(v-0.5)^2),lower=0.36,upper=0.49);
    Real weight,gradient,path;
  equation
    weight=scale*(1-falloff.fraction);
    gradient=amplitude*cos(swell.angle);
    path=0.25*min(depth,6);
    x=originE+((east-originE)-path*(waveE*gradient+weight*(slopeE-128/255)));
    y=originN+((north-originN)-path*(waveN*gradient+weight*(slopeN-128/255)));
  end RefractedEntry;
  annotation(Documentation(info="<html>
<p>Use <code>TileVertex</code> at the common boundary of two grid resolutions. Matching the
fine edge to the next coarser spacing prevents gaps as the eye moves between tiles.</p>
</html>"));
end SurfaceGrid;
