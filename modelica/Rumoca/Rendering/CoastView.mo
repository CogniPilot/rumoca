// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package CoastView "Beach contours, breaking-wave ribbons and nearby wind-sea strips"
  model Layout "Fixed mesh resolution per wind-sea cell and reproducible spray samples"
    output Real columns,rows,drops,seed;
  equation
    columns=21;
    rows=14;
    drops=164;
    seed=4318;
  end Layout;

  model Frame "Keep local wind seas visible offshore, independently of the beach survey"
    input Real enabled,spray,detail,eyeX,eyeY,eyeZ,cx,cy,tide,swell,wind;
    input Real oldDetail,oldTide,oldAmplitude;
    output Real shoreWind,amplitude,beach,windSea,shoreSpray,rockDetail,caps,spindrift;
    output Real columns,rows,instances,rebuild,survey;
  protected
    Real strength;
    CoastCycle.Amplitude combined(swell=swell,wind=shoreWind);
  equation
    strength=min(1,max(0,(wind-3.4)/9.46));
    shoreWind=.24*strength*strength;
    amplitude=combined.amplitude;
    beach=noEvent(if enabled>0 and (eyeX-cx)^2+(eyeY-cy)^2+eyeZ^2<135^2 then 1 else 0);
    windSea=noEvent(if enabled>0 and detail>=2 then 1 else 0);
    shoreSpray=noEvent(if spray>0 and detail>1 then beach else 0);
    rockDetail=noEvent(if spray>0 then detail else 1);
    caps=noEvent(if wind>3.4 and abs(eyeZ-tide)<16 then windSea else 0);
    spindrift=noEvent(if spray>0 and detail>=3 and wind>6 then caps else 0);
    columns=noEvent(if detail>=3 then 17 else 13);
    rows=noEvent(if detail>=3 then 11 else 9);
    instances=columns*rows;
    rebuild=noEvent(if abs(detail-oldDetail)>0 then beach else 0);
    survey=noEvent(if abs(tide-oldTide)>=.005 or abs(amplitude-oldAmplitude)>=.002 then beach else rebuild);
  end Frame;

  model Ribbon "Resolve the crest silhouette at grazing angles and smooth the shoreline over about one metre"
    input Real detail,stations;
    output Real segments,steps,drops,particles,washSteps,radius,stride;
  equation
    segments=noEvent(if detail>=3 then 1200 else 240*detail);
    steps=noEvent(if detail>=3 then 1.5*stations else stations);
    drops=noEvent(if detail>=3 then 15 elseif detail>1 then 9 else 0);
    particles=(segments+1)*drops;
    washSteps=8+4*detail;
    radius=-noEvent(floor(-segments/90));
    stride=-noEvent(floor(-segments/170));
  end Ribbon;

  model SurveyRay "Stop on the inner beach before reaching the opposite headland"
    input Real tide,amplitude,i,count;
    output Real x,y,level,first,limit,iterations;
  protected
    Real angle;
    CoastCycle.BreakingDepth contour(amplitude=abs(amplitude));
  equation
    angle=i*2*atan2(0,-1)/count;
    x=cos(angle);
    y=sin(angle);
    level=tide-contour.depth;
    first=noEvent(if y< -.5 and x<.15 then 22 else limit);
    limit=80;
    iterations=16;
  end SurveyRay;

  model SurveyPoint "Local survey coordinates and position of the corresponding crest"
    input Real x,y,distance,cx,cy;
    output Real u,v,east,north;
  equation
    u=x*distance;
    v=y*distance;
    east=cx+u;
    north=cy+v;
  end SurveyPoint;

  model Smooth "Triangular window on the closed contour"
    input Real offset,radius;
    output Real weight;
  equation
    weight=(radius-abs(offset))/(radius*radius);
  end Smooth;

  model Transect "Project the measured swash width onto the inward-facing contour normal"
    input Real x,y,cx,cy,ax,ay,bx,by,width;
    output Real dx,dy;
  protected
    Real tangent,nx,ny,alignment,span;
  equation
    tangent=max(.001,sqrt((bx-ax)^2+(by-ay)^2));
    nx=(ay-by)/tangent;
    ny=(bx-ax)/tangent;
    alignment=((cx-x)*nx+(cy-y)*ny)/max(.001,sqrt((cx-x)^2+(cy-y)^2));
    span=max(.18,width*alignment);
    dx=nx*span;
    dy=ny*span;
  end Transect;
  annotation(Documentation(info="<html>
<p><code>Layout</code> sets 21 columns, 14 rows and 164 droplet samples with seed 4318. Use
this layout to compare the same spray pattern under different wind conditions.</p>
</html>"));
end CoastView;
