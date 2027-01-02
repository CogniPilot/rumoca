within Rumoca.Rendering;
package PierView "Harbor jetty interaction with an incident wave already corrected for shelter"
  import Heave=Rumoca.Marine.Harbor.LandingHeave;
  constant Real panels[2,5]=[39,41,19.7,29.6,.84;36.65,43.35,17.6,19.7,.84]
    "Deck west, east, south, north and neutral elevation in metres";
  constant Real piles[2,4]=[.96,27.33,29.2,1.64;3.17,17.75,19.55,4.16]
    "Offset from centre, south and north stations, top";
  constant Real joints[4]={40,25.46,6.45,.18}
    "Centreline, hinge station, gangway length, deck thickness";
  constant Real rings[6]={.9,2.8,17.51,.53,.215,.072}
    "Fender offsets, station, neutral elevation and torus radii";

  model Survey "Shared visual and contact geometry"
    output Real waterplane[3,2]=Heave.stations;
    output Real decks[2,5]=panels;
    output Real posts[2,4]=piles;
    output Real gangway[4]=joints;
    output Real fenders[6]=rings;
  end Survey;

  model LandingFrame "Sample the displayed sea once per frame, resetting after a time discontinuity"
    input Real elapsed,priorDeck,priorSpeed,west,center,east;
    output Real target,count,step,deck,speed;
  protected
    Real level;
  equation
    level=Heave.meanLevel(west,center,east);
    target=Heave.equilibrium(level,Heave.freeboard,Heave.low,Heave.high);
    count=noEvent(if elapsed>0 and elapsed<.5 then -floor(-elapsed/.01) else 0);
    step=elapsed/max(1,count);
    deck=noEvent(if count>0 then priorDeck else target);
    speed=noEvent(if count>0 then priorSpeed else 0);
  end LandingFrame;

  model LandingStep "Semi-implicit step for a preview without a solver-provided deck pose"
    input Real target,step,priorDeck,priorSpeed;
    output Real deck,speed;
  equation
    speed=priorSpeed+step*Heave.acceleration(priorDeck,priorSpeed,target,
      Heave.frequency,Heave.damping,Heave.low,Heave.high);
    deck=priorDeck+step*speed;
  end LandingStep;

  model Gangway "Hinged walkway height and along-deck slope"
    input Real y,level;
    output Real height,slope;
  protected
    Real drop,reach,ratio;
  equation
    drop=panels[1,5]-level;
    reach=sqrt(max(1,joints[3]^2-drop*drop));
    ratio=min(1,max(0,(joints[2]-y)/reach));
    height=panels[1,5]-drop*ratio;
    slope=noEvent(if ratio>0 and ratio<1 then drop/reach else 0);
  end Gangway;

  model ReefPierDeck "Signed deck footprint and moving gangway over the floating landing"
    input Real east,north,up,dock;
    output Real top,span,inside,scatter;
  protected
    Gangway ramp(y=north,level=dock);
    Real x,low,walk,head;
  equation
    x=abs(east-joints[1]);
    top=noEvent(if north<=panels[2,4] and x>panels[1,2]-joints[1] then dock else ramp.height);
    walk=max(x-(panels[1,2]-joints[1]),max(panels[1,3]-north,north-panels[1,4]));
    head=max(x-(panels[2,2]-joints[1]),max(panels[2,3]-north,north-panels[2,4]));
    span=min(walk,head);
    low=noEvent(if north<panels[2,4] then min(dock-.76,top-joints[4]) else top-joints[4]);
    inside=noEvent(if span<=0 and up>=low and up<=top then 1 else 0);
    scatter=noEvent(if span>1.35 then 0 else 1);
  end ReefPierDeck;

  model ReefPierPiles "Nearest of four paired piles, breaking distance ties southward"
    input Real east,north;
    output Real dx,dy;
  protected
    Real x,ax,ay,bx,by,side;
    Real nearer;
  equation
    x=east-joints[1];
    ax=abs(x)-piles[1,1];
    bx=abs(x)-piles[2,1];
    ay=north-noEvent(if 2*north>piles[1,2]+piles[1,3] then piles[1,3] else piles[1,2]);
    by=north-noEvent(if 2*north>piles[2,2]+piles[2,3] then piles[2,3] else piles[2,2]);
    nearer=(bx*bx+by*by)-(ax*ax+ay*ay);
    side=noEvent(if x>0 then 1 elseif x<0 then -1 else 0);
    dx=side*noEvent(if nearer<0 then bx else ax);
    dy=noEvent(if nearer<0 then by else ay);
  end ReefPierPiles;

  model ReefPierCrest "Runup on the incident side of the pile and spray at a partially submerged edge"
    input Real up,level,bearing,seconds,top,span,dx,dy;
    output Real height;
  protected
    Real radius,facing,incident,response,crest,soffit,impact;
    SurfaceDetail.Ramp falloff(value=radius,lower=.09,upper=1.1);
    SurfaceDetail.Ramp underside(value=crest,lower=soffit-.10,upper=soffit+.13);
    SurfaceDetail.Ramp flooded(value=crest,lower=top,upper=top+.50);
    SurfaceDetail.Ramp edge(value=span,lower=0,upper=.12);
  equation
    radius=sqrt(dx*dx+dy*dy);
    facing=(dx*cos(bearing)+dy*sin(bearing))/max(radius,.01);
    incident=min(.32,max(-.25,up-level));
    response=(1-falloff.fraction)*(.5-.48*facing);
    crest=up+response*(.38*incident+.11*abs(incident)*sin(14*radius-11.7*seconds));
    soffit=top-joints[4];
    impact=underside.fraction*(1-flooded.fraction);
    height=crest+.105*impact*exp(-7*abs(span-.12))*edge.fraction;
  end ReefPierCrest;

  model ReefPierHeight "Restrict runup and spray to the moving deck footprint"
    input Real east,north,up,dock,level,bearing,seconds;
    output Real height;
  protected
    ReefPierDeck deck(east=east,north=north,up=up,dock=dock);
    ReefPierPiles nearby(east=east,north=north);
    ReefPierCrest crest(up=up,level=level,bearing=bearing,seconds=seconds,
      top=deck.top,span=deck.span,dx=nearby.dx,dy=nearby.dy);
  equation
    height=noEvent(if deck.scatter>0 then crest.height else up);
  end ReefPierHeight;

  model ReefFenderSite "Locate the sample in the moving landing before tracing the rubber fenders"
    input Real east,north,up,dock;
    output Real x,y,z,inside;
  equation
    x=east-joints[1];
    y=north-rings[3];
    z=up-(dock-(panels[1,5]-rings[4]));
    inside=noEvent(if abs(y)<=1.2 and abs(x)<=4.3 then 1 else 0);
  end ReefFenderSite;

  model FenderStep "Hold the first hit or stop beyond the finite water path"
    input Real east,north,up,eyeX,eyeY,eyeZ,path;
    output Real transmission,nextPath;
  protected
    Real x,y,z,dx,radial,gap;
    SurfaceDetail.Ramp farAway(value=path,lower=.03,upper=1);
  equation
    x=abs(east-path*eyeX);
    y=north-path*eyeY;
    z=up-path*eyeZ;
    dx=min(abs(x-rings[1]),abs(x-rings[2]));
    radial=sqrt(dx*dx+z*z)-rings[5];
    gap=sqrt(radial*radial+y*y)-rings[6];
    transmission=noEvent(if gap<.002 then .86*(1-farAway.fraction) else 0);
    nextPath=noEvent(if path>1 or gap<.002 then path else path+gap);
  end FenderStep;

  model ReefFender "Resolve the seven-step fender ray inside the landing bounds"
    input Real x,y,z,eyeX,eyeY,eyeZ;
    output Real transmission;
  protected
    FenderStep ray[7](each east=x,each north=y,each up=z,each eyeX=eyeX,each eyeY=eyeY,each eyeZ=eyeZ);
  equation
    ray[1].path=0;
    for i in 2:7 loop
      ray[i].path=ray[i-1].nextPath;
    end for;
    transmission=ray[7].transmission;
  end ReefFender;
  annotation(Documentation(info="<html>
<p>Sample the incident sea after shelter attenuation. <code>LandingFrame</code> uses the
displayed wave for the landing geometry, so applying the shelter factor again would reduce the
motion twice.</p>
</html>"));
end PierView;
