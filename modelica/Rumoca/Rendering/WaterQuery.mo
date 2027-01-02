within Rumoca.Rendering;
package WaterQuery "Sample the incident sea and both wetted hull tracks in ENU metres"
  model PeriodicCell "Wrap a square wave field at its zero-based sampling points"
    input Real east,north "Position relative to the grid origin in metres";
    input Real period "Length of one side in metres, zero for a disabled field";
    input Real count "Positive number of samples along each axis";
    output Real column,row "Fractional sample indices";
    output Real u,v "Texel-centred coordinates for a repeating texture";
  protected
    Real e,n;
  equation
    e=noEvent(if period>0 then east/period else 0);
    n=noEvent(if period>0 then north/period else 0);
    column=count*(e-noEvent(floor(e)));
    row=count*(n-noEvent(floor(n)));
    u=(column+.5)/count;
    v=(row+.5)/count;
    annotation(Documentation(info="<html>
<p>Supply a positive sample count. With a 10 m period and 20 samples, east −1 m wraps to
column 18. Texture coordinates add half a sample before dividing by the count. A disabled
field gives zero column and row.</p>
</html>"));
  end PeriodicCell;

  model WaterCell "Wrap a point on the periodic 32 by 32 incident grid"
    input Real east,north,spacing;
    output Real column,row;
  protected
    PeriodicCell cell(east=east,north=north,period=32*spacing,count=32);
  equation
    column=cell.column;
    row=cell.row;
    annotation(Documentation(info="<html>
<p>Specify spacing in metres. The grid repeats every 32 spacings along each axis. Moving east
by one spacing advances the fractional column by one modulo 32. The sampling indices start at
zero.</p>
</html>"));
  end WaterCell;

  model WaterSprayPoint "Transform an advected bow drop from the hull frame to ENU"
    input Real startF,startL,launchF,launchL,launchZ,flux,forward,lateral,clock_s,sampleIndex;
    input Real originE,originN,aheadE,aheadN,spacing;
    output Real east,north,lift,radius_m,visibility,column,row;
  protected
    WaterDroplet drop(startF=startF,startL=startL,launchF=launchF,launchL=launchL,launchZ=launchZ,
      flux=flux,forward=forward,lateral=lateral,clock_s=clock_s,seed=sampleIndex+1);
    WaterCell cell(east=east,north=north,spacing=spacing);
  equation
    east=originE+drop.localF*aheadE-drop.localL*aheadN;
    north=originN+drop.localF*aheadN+drop.localL*aheadE;
    lift=drop.lift;
    radius_m=drop.radius_m;
    visibility=drop.visibility;
    column=cell.column;
    row=cell.row;
    annotation(Documentation(info="<html><p>The zero-based particle index determines the droplet trajectory. The returned periodic grid coordinates locate the water surface below the droplet in the same frame. Add the lift to the sampled elevation before projecting the particle.</p></html>"));
  end WaterSprayPoint;

  model WaterOffset "Cull distant wakes and transform near-field samples into the hull frame"
    input Real east,north,originE,originN,aheadE,aheadN;
    output Real forward,lateral,inWake,nearBow;
  protected
    Real e,n;
  equation
    e=east-originE;
    n=north-originN;
    forward=e*aheadE+n*aheadN;
    lateral=n*aheadE-e*aheadN;
    inWake=if noEvent(aheadE*aheadE+aheadN*aheadN>=.5 and e*e+n*n<=128*128) then 1 else 0;
    nearBow=if noEvent(max(abs(forward),abs(lateral))<4) then 1 else 0;
  end WaterOffset;

  model WaterBowPoint "Bow response and surface derivatives in the fixed ENU frame"
    input Real forward,lateral,stemF,stemL,slip,halfWidth,head,breaking,pixel,aheadE,aheadN;
    output Real height,eastSlope,northSlope,foam;
  protected
    WaterBow bow(aft=stemF-forward,across=lateral-stemL,slip=slip,halfWidth=halfWidth,
      head=head,breaking=breaking,pixel=pixel);
  equation
    height=bow.height;
    eastSlope=bow.forwardSlope*aheadE-bow.leftSlope*aheadN;
    northSlope=bow.forwardSlope*aheadN+bow.leftSlope*aheadE;
    foam=bow.foam;
  end WaterBowPoint;

  model WetPair "A dry sample separates the trail before and after a hull lifts clear"
    input Real head,tail;
    output Real connected;
  equation
    connected=if noEvent(min(head,tail)>0) then 1 else 0;
  end WetPair;

  model TrackOffset "Residual offset from a point projected onto a recorded interval"
    input Real x,y,dx,dy,along;
    output Real east,north,distanceSq;
  equation
    east=x-dx*along;
    north=y-dy*along;
    distanceSq=east*east+north*north;
  end TrackOffset;

  model WaterSegment "Nearest-point update for one consecutive pair of recorded stern samples"
    input Real east,north,headE,headN,headPower,headAge,tailE,tailN,tailPower,tailAge,arc,best;
    output Real advance,take,nextArc,distanceSq,run,strength,age,tangentE,tangentN,offsetE,offsetN;
  protected
    Real e,n,span,inverse,along,fraction,wet;
    WetPair pair(head=headPower,tail=tailPower);
    TrackOffset offset(x=east-headE,y=north-headN,dx=tangentE,dy=tangentN,along=along);
  equation
    // Repeated times pad the buffer. A dry sample breaks the polyline so
    // the next touchdown cannot draw a connector through the air.
    advance=if noEvent(tailAge>headAge) then 1 else 0;
    e=tailE-headE;
    n=tailN-headN;
    span=sqrt(e*e+n*n);
    wet=if noEvent(pair.connected>0 and span>.001) then advance else 0;
    inverse=1/max(.001,span);
    tangentE=e*inverse;
    tangentN=n*inverse;
    along=min(span,max(0,(east-headE)*tangentE+(north-headN)*tangentN));
    offsetE=offset.east;
    offsetN=offset.north;
    distanceSq=offset.distanceSq;
    take=if noEvent(distanceSq<best) then wet else 0;
    nextArc=arc+wet*span;
    run=arc+along;
    fraction=along*inverse;
    strength=(1-fraction)*headPower+fraction*tailPower;
    age=(1-fraction)*headAge+fraction*tailAge;
  end WaterSegment;

  model WaterTrace "Evaluate the winning segment and rotate its wake gradients into ENU"
    input Real run,distanceSq,age,strength,tangentE,tangentN,offsetE,offsetN,pixel;
    output Real height,eastSlope,northSlope,foam;
  protected
    Real distance_m,normalSlope,visible;
    WaterTrail trail(run=run,across=distance_m,age=age,strength=strength,pixel=pixel);
  equation
    distance_m=sqrt(distanceSq);
    visible=if noEvent(distance_m<=min(1000,1+4*pixel) and strength>0) then 1 else 0;
    normalSlope=trail.crossSlope/max(.002,distance_m);
    height=visible*trail.height;
    eastSlope=visible*(trail.aftSlope*tangentE+normalSlope*offsetE);
    northSlope=visible*(trail.aftSlope*tangentN+normalSlope*offsetN);
    foam=visible*trail.foam;
  end WaterTrace;
  annotation(Documentation(info="<html>
<p>Convert local metres to periodic samples with
<a href=\"modelica://Rumoca.Rendering.WaterQuery.PeriodicCell\">PeriodicCell</a>. Use
<a href=\"modelica://Rumoca.Rendering.WaterQuery.WaterCell\">WaterCell</a> for a fixed 32 by
32 grid. The wake models also track whether the hull touches the water, so a dry interval can
break a trail.</p>
</html>"));
end WaterQuery;
