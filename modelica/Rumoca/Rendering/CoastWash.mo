// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CoastWash "The shallow sheet left on a surveyed beach and foam on the nearby rocks"
  model Daylight "Storm attenuation shared by spray, froth and the wet beach"
    input Real sunUp,storm;
    output Real day,foamLight;
  protected
    SurfaceDetail.Ramp high(value=sunUp,lower=-.12,upper=.22);
  equation
    day=high.fraction*(1-.48*storm);
    foamLight=.1+.9*day;
  end Daylight;

  model SheetMotion "The bore deposits a slowing film that drains before the next crest"
    input Real phase,facing,strength,harbor,amplitude,span,duration,dirX,dirY,nx,ny,limit,travel;
    output Real front,edge,fade,back,power,climb,rangeM,film;
  protected
    Real age,still,t,bore;
    CoastCycle.BoreTravel surge(phase=min(age,duration),span=span,duration=duration);
    SurfaceDetail.Ramp beat(value=amplitude,lower=.015,upper=.44);
    SurfaceDetail.Ramp drain(value=age,lower=duration+1.46,upper=6.12);
    SurfaceDetail.Ramp early(value=age,lower=.32,upper=.62);
    SurfaceDetail.Ramp late(value=age,lower=4.84,upper=6.25);
    SurfaceDetail.Ramp lip(value=abs(edge-.16),lower=0,upper=.47);
    SurfaceDetail.Ramp collapse(value=age,lower=.47*duration,upper=duration+.22);
    SurfaceDetail.Ramp wet(value=edge,lower=-.18,upper=.12);
  equation
    age=phase-6.2831853*noEvent(floor(phase/6.2831853));
    power=(.63+.37*facing)*(.55+.45*strength)*harbor;
    climb=(.25+.60*beat.fraction)*power;
    still=min(limit,span/max(.15,dirX*nx+dirY*ny));
    rangeM=still+(limit-still)*climb/.93;
    t=min(1,max(0,(age-duration)/1.46));
    back=drain.fraction;
    front=still*surge.run/span+(rangeM-still)*t*(2-t)-rangeM*back;
    edge=front-travel;
    fade=early.fraction*(1-late.fraction);
    bore=(1-collapse.fraction)*power;
    film=(.006+fade*(.014+(1-lip.fraction)*(.025+.032*bore)*(1-back)))*wet.fraction;
  end SheetMotion;

  model SheetVertex "Elevate the visible film and carry bubbles with the advancing edge"
    input Real x,y,z,incident,shortWave,tide,travel,limit,clock_s;
    input Real shoreX,shoreY,centerX,centerY,phase,facing,strength,harbor,amplitude,span,duration,nx,ny;
    output Real up,visible,depth,highMark,remaining,u,v,edge,back,power;
  protected
    CoastCycle.Axis ray(x=centerX-shoreX,y=centerY-shoreY);
    SheetMotion wave(phase=phase,facing=facing,strength=strength,harbor=harbor,amplitude=amplitude,
      span=span,duration=duration,dirX=ray.nx,dirY=ray.ny,nx=nx,ny=ny,limit=limit,travel=travel);
    Real base;
    SurfaceDetail.Ramp land(value=z,lower=tide+.25,upper=tide+.75);
  equation
    base=incident+shortWave;
    up=max(z,base)+.006+wave.film;
    visible=wave.fade*(1-land.fraction);
    depth=z-base;
    highMark=(wave.rangeM-travel)*.54+(wave.climb+tide-z)*3.7*.46;
    remaining=limit-travel;
    u=x-ray.nx*wave.front-.06*clock_s;
    v=y-ray.ny*wave.front+.087*clock_s;
    edge=wave.edge;
    back=wave.back;
    power=wave.power;
  end SheetVertex;

  model SheetGrain "Fade both ends of each fitted strip and rotate the coarse foam sample"
    input Real u,v,travel,highMark,remaining,fade;
    output Real broadX,broadY,visible,bias;
  protected
    SurfaceDetail.Ramp first(value=travel,lower=0,upper=.62);
    SurfaceDetail.Ramp last(value=remaining,lower=0,upper=.24);
    Real alpha;
  equation
    broadX=.102*u-.074*v;
    broadY=.074*u+.102*v;
    alpha=fade*first.fraction*last.fraction;
    visible=noEvent(if alpha<.002 or highMark<-.38 then 0 else alpha);
    bias=3;
  end SheetGrain;

  model SheetCoverage "Displace the coverage lookup with the local grain"
    input Real x,y,grainX,grainY;
    output Real u,v;
  equation
    u=x+.33*grainX;
    v=y+.33*grainY;
  end SheetCoverage;

  model SheetDrain "Stretch fine foam into drainage streaks without mirroring the lattice"
    input Real x,y,cx,cy,foamX,foamY,grainX,grainY,coverage,travel,back;
    output Real nx,ny,u,v,s,t;
  protected
    Real inverse,drift,crossFlow,dx,dy;
  equation
    inverse=1/max(.00001,sqrt((cx-x)^2+(cy-y)^2));
    nx=(cx-x)*inverse;
    ny=(cy-y)*inverse;
    drift=travel*.47*back;
    crossFlow=.25*back*(coverage-.3);
    dx=foamX+.18*grainX-nx*drift-ny*crossFlow;
    dy=foamY+.18*grainY-ny*drift+nx*crossFlow;
    u=.36*dx+.23*dy;
    v=-.23*dx+.36*dy;
    s=.57*dx-.96*dy+.23*back;
    t=.96*dx+.57*dy+.23*back;
  end SheetDrain;

  model SheetCover "Resolve the cap, outer rim, residual film and exposed wet sand"
    input Real edge,back,power,depth,highMark,coverage,cells,lace;
    output Real bubbles,sand,cover,whiteShare;
  protected
    Real d,width,cap,rim,damp,film,froth;
    SurfaceDetail.Ramp body(value=abs(d-.09),lower=.02,upper=width);
    SurfaceDetail.Ramp rimEdge(value=abs(d-.045),lower=.012,upper=.085);
    SurfaceDetail.Ramp white(value=bubbles+.20*cap+.26*rim+.34*(coverage-.33)-.14*back-.05*min(d,2),
      lower=.24,upper=.61);
    SurfaceDetail.Ramp wet(value=d,lower=-.05,upper=.04);
    SurfaceDetail.Ramp bed(value=depth,lower=-.27,upper=.09);
    SurfaceDetail.Ramp strip(value=highMark+.32*(coverage-.3),lower=-.09,upper=.21);
  equation
    bubbles=.61*cells+.39*lace;
    d=edge+.63*(coverage-.3)+.19*(cells-.38);
    width=.10+.31*coverage+.21*power;
    cap=1-body.fraction;
    rim=1-rimEdge.fraction;
    sand=bed.fraction;
    damp=back*sand*strip.fraction;
    film=.26*damp*(1-wet.fraction)+(.03+.31*sand)*wet.fraction;
    froth=wet.fraction*white.fraction*(.48+.51*cap)*(.68+.32*power)*(1-.63*back);
    cover=film*(1-froth)+froth;
    whiteShare=froth/max(.001,cover);
  end SheetCover;

  model SheetSky "Direction and strength of sky and solar reflections in the film"
    input Real x,y,z,eyeX,eyeY,eyeZ,nx,ny,grainX,grainY,sunX,sunY,sunZ,sand;
    output Real u,v,gloss,specular;
  protected
    ShoreSample.ShoreEye eye(east=x,north=y,up=z,eyeE=eyeX,eyeN=eyeY,eyeU=eyeZ);
    Real a,b,unit,incidence,rx,ry,rz;
  equation
    a=.10*nx+.05*(grainX-.5);
    b=.10*ny+.05*(grainY-.5);
    unit=1/sqrt(1+a*a+b*b);
    incidence=(a*eye.rayE+b*eye.rayN+eye.rayU)*unit;
    rx=2*incidence*(a*unit)-eye.rayE;
    ry=2*incidence*(b*unit)-eye.rayN;
    rz=2*incidence*unit-eye.rayU;
    u=.5+atan2(ry,rx)/6.2831853;
    v=(asin(min(1,max(0,rz)))+.09)/1.66079633;
    gloss=.64*(1-min(1,max(0,incidence)))^4*sand;
    specular=exp(230*log(max(1e-20,rx*sunX+ry*sunY+rz*sunZ)))*sand;
  end SheetSky;

  model SheetPixel "Blend the water, reflected sky and patchy froth by their coverage"
    input Real bubbles,sand,cover,share,gloss,specular,skyR,skyG,skyB,sunUp,storm,fade,under;
    output Real red,green,blue,alpha;
  protected
    Daylight sky(sunUp=sunUp,storm=storm);
    Real light,white,r,g,b;
  equation
    light=.09+.91*sky.day;
    white=(.76+.43*bubbles)*share;
    r=(.061+.099*sand)*(1-gloss)+skyR*gloss+2*specular;
    g=(.19+.055*sand)*(1-gloss)+skyG*gloss+1.7*specular;
    b=(.20+.06*sand)*(1-gloss)+skyB*gloss+1.28*specular;
    red=(r*(1-share)+.93*white)*light;
    green=(g*(1-share)+.96*white)*light;
    blue=(b*(1-share)+.97*white)*light;
    alpha=fade*(1-under)*cover;
  end SheetPixel;

  model RockVertex "Lift the wash along the impact side of a submerged boulder"
    input Real x,y,incident,shortWave,waveX,waveY,clock_s,depth,froth;
    output Real up,u,v;
  equation
    up=incident+shortWave+(.009+.046*froth*(1-depth));
    u=x*.74-.16*clock_s*waveX+.14*depth;
    v=y*.74-.16*clock_s*waveY;
  end RockVertex;

  model RockGrain "Two scales of foam around a rock"
    input Real x,y,r,b;
    output Real u,v,s,t;
  equation
    u=x+.19*(r-.5);
    v=y+.19*(b-.5);
    s=x*3+.17*(r-.5);
    t=y*3+.17*(b-.5);
  end RockGrain;

  model RockPixel "Aeration and light falloff from the boulder to the edge of the foam"
    input Real depth,froth,r,cells,lace,sunUp,storm,under;
    output Real red,green,blue,alpha;
  protected
    Daylight sky(sunUp=sunUp,storm=storm);
    Real fill,light;
    SurfaceDetail.Ramp foam(value=fill+.38*froth-.52*depth,lower=.08,upper=.53);
    SurfaceDetail.Ramp edge(value=depth,lower=.58,upper=1);
  equation
    fill=.68*cells+.45*lace+.15*(r-.5);
    light=sky.foamLight*(.74+.53*fill);
    red=.87*light;
    green=.95*light;
    blue=.96*light;
    alpha=(1-under)*froth*foam.fraction*(1-edge.fraction);
  end RockPixel;
  annotation(Documentation(info="<html>
<p><code>Daylight</code> multiplies the solar contribution by <code>1 - 0.48*storm</code>. Use
the same storm value for wet sand, foam and spray when comparing brightness across a breaking
wave.</p>
</html>"));
end CoastWash;
