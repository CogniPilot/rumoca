within Rumoca.Rendering;
package BowSheet "Breaking crest texture and aerated streaks along a wet chine"
  model Grid "Coordinates shared by the displacement solver and the foam texture"
    import Patch=Rumoca.Marine.Environment.BowWavePatch;
    input Real cabin;
    output Real x,y,columns,rows,spacing,extent;
  equation
    x=Patch.foamX;
    y=Patch.foamY;
    columns=Patch.foamColumns;
    rows=Patch.foamRows;
    spacing=Patch.foamStep;
    extent=if noEvent(cabin>.5) then Patch.planingLength else Patch.standardLength;
  end Grid;

  model ProfileBlend "Filter the station packet in hull coordinates"
    input Real previous,dt;
    output Real blend;
  equation
    blend=if noEvent(previous>0 and dt>0) then 1-exp(-dt/.09) else 1;
  end ProfileBlend;

  model ProfileStep
    input Real previous,current,blend;
    output Real value;
  equation
    value=previous+blend*(current-previous);
  end ProfileStep;

  model SheetAdvection "Only the foam texture drifts on a steady bow wave"
    input Real power,firstAft,lastAft,lastPhase,dt,speed,slender;
    output Real energy,distance,phase;
  equation
    energy=max(0,min(1,power*1.6));
    distance=lastAft-firstAft;
    phase=lastPhase+dt*speed*(8-4*slender)/max(1e-9,distance);
  end SheetAdvection;

  model SheetFold "Precompute the spanwise shape of the breaking lip"
    input Real v;
    output Real face,curl,height;
  equation
    face=max(0,sin(3.141592653589793*v));
    curl=exp(-((v-.47)^2)/.014);
    height=face^.82;
  end SheetFold;

  model SheetRow "Position one cross section between two of the 25 release stations"
    input Real u,slender,side,energy,distance,x,y,c,s,reach,lead,inset;
    input Real aft0,width0,shoulder0,lip0,aft1,width1,shoulder1,lip1,maxSteps;
    output Real originX,originY,across,lift,breaking,steps;
  protected
    SurfaceDetail.Ramp entry(value=u,lower=0,upper=.18);
    Real root,bank,f,aft,span,trail;
  equation
    root=(1-slender)*(1-entry.fraction);
    bank=1-2*side;
    f=u*24-min(23,noEvent(floor(24*u)));
    aft=aft0*(1-f)+aft1*f;
    span=width0*(1-f)+width1*f;
    lift=sqrt(energy)*(shoulder0*(1-f)+shoulder1*f);
    breaking=energy*(lip0*(1-f)+lip1*f);
    trail=aft-(min(aft,.105*distance)+lead)*root;
    across=bank*(reach+span*(energy+.72*slender*(1-energy)));
    originX=x-c*trail+s*bank*inset*root;
    originY=y-s*trail-c*bank*inset*root;
    steps=if noEvent(slender>0) then 1 else min(maxSteps,max(1,-noEvent(floor(-abs(across)*1.43/.14))));
  end SheetRow;

  model SheetProbe "Space water samples by width, including both feet"
    input Real x,y,c,s,across,slender,i,steps;
    output Real east,north;
  protected
    Real offset;
  equation
    offset=across*(-.20*(1-slender)+(1.43-.43*slender)*i/steps);
    east=x-s*offset;
    north=y+c*offset;
  end SheetProbe;

  model SheetPoint "Fold only the face near the crest, leaving both feet on the water"
    input Real x,y,c,s,across,slender,lift,breaking,v,face,fold,height,steps;
    output Real east,north,low,weight,rise;
  protected
    Real curl,span,f,offset,position;
  equation
    curl=breaking*fold;
    span=v+.18*curl*face;
    f=span*1.43-(.20+.11*slender);
    offset=across*f;
    east=x-s*offset;
    north=y+c*offset;
    position=steps*max(0,min(1,if noEvent(slender>0) then f else span));
    low=min(steps-1,noEvent(floor(position)));
    weight=position-low;
    rise=lift*height*(1+.34*curl);
  end SheetPoint;

  model SheetHeight
    input Real a,b,weight,rise;
    output Real z;
  equation
    z=a+(b-a)*weight+rise-.008;
  end SheetHeight;

  model BowBank "Choose the release strength and drift for each bank"
    input Real bank,leftPower,rightPower,leftPhase,rightPhase;
    output Real strength,drift;
  equation
    strength=(1-bank)*leftPower+bank*rightPower;
    drift=(1-bank)*leftPhase+bank*rightPhase;
  end BowBank;

  model Hash "Deterministic grain at a lattice intersection"
    input Real x,y;
    output Real value;
  protected
    Real a,b,c,h,k;
  equation
    a=x*.1031-noEvent(floor(x*.1031));
    b=y*.103-noEvent(floor(y*.103));
    c=x*.0973-noEvent(floor(x*.0973));
    h=a*(b+33.33)+b*(c+33.33)+c*(a+33.33);
    k=((a+h)+(b+h))*(c+h);
    value=k-noEvent(floor(k));
  end Hash;

  model Noise "Bicubic interpolation of four stationary grains"
    input Real x,y;
    output Real value;
  protected
    Real i,j,u,v,s,t;
    Hash a(x=i,y=j);
    Hash b(x=i+1,y=j);
    Hash c(x=i,y=j+1);
    Hash d(x=i+1,y=j+1);
  equation
    i=noEvent(floor(x));
    j=noEvent(floor(y));
    u=x-i;
    v=y-j;
    s=u*u*(3-2*u);
    t=v*v*(3-2*v);
    value=(1-t)*((1-s)*a.value+s*b.value)+t*((1-s)*c.value+s*d.value);
  end Noise;

  model BowPattern "Drifting curl, foam and axial fade of the breaking sheet"
    input Real u,v,drift;
    output Real curl,foam,fade;
  protected
    Real x,y;
    Noise warp(x=x*.7,y=y*.7);
    Noise coarse(x=x+warp.value,y=y+warp.value);
    Noise medium(x=x*3.7+curl,y=y*3.7+curl);
    Noise fine(x=x*15,y=y*15);
    SurfaceDetail.Ramp entry(value=u,lower=0,upper=.105);
    SurfaceDetail.Ramp tail(value=u+.18*(foam-.5),lower=.28,upper=1);
  equation
    x=12*u-drift;
    y=4*v;
    curl=coarse.value;
    foam=.42*curl+.32*medium.value+.26*fine.value;
    fade=entry.fraction*(1-tail.fraction);
  end BowPattern;

  model BowLace "Stretch bubbles along the chine of a slender hull"
    input Real u,v,drift,curl;
    output Real lace,bubbles;
  protected
    Real x,y,s,t;
    Noise strands(x=s,y=t);
    Noise knots(x=3.8*s,y=3.8*t);
    Noise fine(x=22*x,y=22*y);
    Noise micro(x=6*s+x,y=4*t+y);
    SurfaceDetail.Ramp froth(value=.53*lace+.47*micro.value,lower=.29,upper=.72);
  equation
    x=12*u-drift;
    y=4*v;
    s=7*u-.58*drift;
    t=13*v+1.35*curl;
    lace=.55*strands.value+.29*knots.value+.16*fine.value;
    bubbles=froth.fraction;
  end BowLace;

  model BowSlender "Thin leading lip and holes through the breaking crest"
    input Real v,strength,curl,foam,fade,lace,bubbles;
    output Real red,green,blue,opacity;
  protected
    Real mixFoam,roll,face,fringe,contact,a,b;
    SurfaceDetail.Ramp crest(value=roll,lower=.29,upper=.92);
    SurfaceDetail.Ramp rise(value=roll,lower=.06,upper=.26);
    SurfaceDetail.Ramp fall(value=roll,lower=.38,upper=.83);
    SurfaceDetail.Ramp broken(value=.6*foam+.4*lace+.22*strength,lower=.30,upper=.67);
    SurfaceDetail.Ramp wet(value=v,lower=0,upper=.14);
    SurfaceDetail.Ramp drain(value=roll,lower=.57,upper=.98);
    SurfaceDetail.Ramp holes(value=v,lower=.39,upper=.86);
  equation
    mixFoam=min(1,max(0,foam+.41-.44*(v+.58*(foam-.5))));
    roll=v+.30*(curl-.5)+.20*(lace-.5);
    face=1-crest.fraction;
    fringe=rise.fraction*(1-fall.fraction)*broken.fraction*(.64+.36*bubbles);
    a=min(1,max(0,1.12*fringe+foam*sqrt(strength)*.73));
    b=1-a;
    red=b*(.015+.335*face)+a*(.42+.61*mixFoam);
    green=b*(.14+.43*face)+a*(.58+.41*mixFoam);
    blue=b*(.18+.47*face)+a*(.60+.31*mixFoam);
    contact=wet.fraction*(1-drain.fraction);
    opacity=fade*contact*sqrt(strength)*(.48+.4*fringe+.28*bubbles)*(1-holes.fraction*(.94-.86*bubbles));
  end BowSlender;

  model BowBroad "Foam and sheet coverage on a broad planing bow"
    input Real v,strength,curl,foam,fade;
    output Real red,green,blue,opacity;
  protected
    Real crest,lip,sheet,t;
    SurfaceDetail.Ramp broken(value=foam+.10*strength,lower=.29,upper=.67);
    SurfaceDetail.Ramp edge(value=v,lower=.55,upper=.92);
    SurfaceDetail.Ramp rise(value=crest,lower=.16,upper=.38);
    SurfaceDetail.Ramp fall(value=crest,lower=.48,upper=.74);
    SurfaceDetail.Ramp wet(value=v,lower=0,upper=.09);
    SurfaceDetail.Ramp drain(value=crest,lower=.41,upper=.92);
    SurfaceDetail.Ramp holes(value=v+.24*(foam-.5),lower=.37,upper=.87);
    SurfaceDetail.Ramp coverage(value=foam+.23*lip,lower=.22,upper=.58);
  equation
    crest=v+.38*(foam-.5)+.21*(curl-.5);
    lip=rise.fraction*(1-fall.fraction);
    sheet=wet.fraction*(1-drain.fraction)*(1-holes.fraction)*(.24+.76*coverage.fraction);
    t=min(1,broken.fraction+.48*lip);
    red=.12+1.06*t;
    green=.32+.91*t;
    blue=.37+.88*t;
    opacity=fade*(1-.3*edge.fraction)*sqrt(strength)*sheet*(.44+.46*broken.fraction+.28*lip);
  end BowBroad;

  model BowLight "Sun-facing reflection, backlighting and twilight attenuation of the spray"
    input Real baseR,baseG,baseB,alpha,facing,backlit,sunUp,storm;
    output Real red,green,blue,opacity;
  protected
    SurfaceDetail.Ramp day(value=sunUp,lower=-.12,upper=.22);
    SurfaceDetail.Ramp high(value=sunUp,lower=0,upper=.36);
    Real brightness,weight;
  equation
    weight=day.fraction*(1-.56*storm);
    brightness=weight*(.74+.31*max(0,facing)+.43*max(0,backlit)^4);
    red=baseR*(.055*(1-weight)+(.91+.09*high.fraction)*brightness);
    green=baseG*(.09*(1-weight)+(.61+.38*high.fraction)*brightness);
    blue=baseB*(.14*(1-weight)+(.41+.55*high.fraction)*brightness);
    opacity=if noEvent(alpha<.01) then 0 else min(.94,alpha);
  end BowLight;

  model BowPixel "Light the breaking sheet with its measured surface tangents"
    input Real u,v,strength,drift,slender;
    input Real east,north,up,eyeE,eyeN,eyeU,sunE,sunN,sunU,storm;
    input Real dxE,dxN,dxU,dyE,dyN,dyU;
    output Real red,green,blue,opacity;
  protected
    Real nx,ny,nz,x,y,z;
    BowPattern pattern(u=u,v=v,drift=drift);
    BowLace detail(u=u,v=v,drift=drift,curl=pattern.curl);
    BowSlender lip(v=v,strength=strength,curl=pattern.curl,foam=pattern.foam,
      fade=pattern.fade,lace=detail.lace,bubbles=detail.bubbles);
    BowBroad broad(v=v,strength=strength,curl=pattern.curl,foam=pattern.foam,fade=pattern.fade);
    BowLight light(
      baseR=if noEvent(slender>0) then lip.red else broad.red,
      baseG=if noEvent(slender>0) then lip.green else broad.green,
      baseB=if noEvent(slender>0) then lip.blue else broad.blue,
      alpha=if noEvent(slender>0) then lip.opacity else broad.opacity,
      facing=(nx*sunE+ny*sunN+nz*sunU)/max(1e-12,sqrt(nx*nx+ny*ny+nz*nz)),
      backlit=(x*sunE+y*sunN+z*sunU)/max(1e-12,sqrt(x*x+y*y+z*z)),sunUp=sunU,storm=storm);
  equation
    nx=dxN*dyU-dxU*dyN;
    ny=dxU*dyE-dxE*dyU;
    nz=dxE*dyN-dxN*dyE;
    x=east-eyeE;
    y=north-eyeN;
    z=up-eyeU;
    red=light.red;
    green=light.green;
    blue=light.blue;
    opacity=light.opacity;
  end BowPixel;

  annotation(Documentation(info="<html><p>Each hull supplies two banks of release stations. The sheet follows the water surface between stations. Its surface coordinates carry the foam downstream independently of changes in hull pose.</p><p><code>BowPixel</code> combines the slender or broad profile with the sun direction, sight line and two screen-space derivatives of position. A folded or collapsed triangle has a finite reflection even when its normal vanishes.</p></html>"));
end BowSheet;
