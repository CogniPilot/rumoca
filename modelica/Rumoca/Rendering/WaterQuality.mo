// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package WaterQuality "Draw budgets for a water viewport"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  model Buffer "Limit the scene buffer independently of the GUI resolution"
    input Real pixels,ratio,detail,mobile,width,height,deviceRatio,scale;
    output Real pixelRatio;
  protected
    Real area,limit,sampling;
  equation
    area=noEvent(if mobile>0 then min(pixels,if detail<2 then 420000 else 900000) else pixels);
    limit=noEvent(if mobile>0 then min(ratio,1) else ratio);
    sampling=noEvent(if mobile<=0 and detail>=3 then max(deviceRatio,4/3) else deviceRatio);
    pixelRatio=min(sampling,min(limit,sqrt(area/max(1,width*height))))*scale;
  end Buffer;

  model Effects "A preset caps independently saved user choices"
    input Real detail,shadowSize,shaftSteps,mobile;
    input Real mirrors,bending,shadows,sprayEnabled,crests,beams;
    output Real reflections,refraction,shadow,spray,breakers,shafts;
  equation
    reflections=noEvent(if detail>=2 then mirrors else 0);
    refraction=noEvent(if detail>=3 then reflections*bending else 0);
    shadow=shadows*noEvent(if mobile>0 then min(1024,shadowSize) else shadowSize);
    spray=noEvent(if detail>=2 then sprayEnabled else 0);
    breakers=crests;
    shafts=shaftSteps*beams;
  end Effects;

  model Resolution "Step down on repeated missed deadlines and wait for sustained headroom to recover"
    input Real interval,elapsed,gap,draw,oldFrames,oldLate,oldWork,oldSteady,prior;
    output Real frames,late,work,steady,scale,ready,changed;
  protected
    Real rate,budget,headroom,overloaded;
  equation
    frames=oldFrames+1;
    late=oldLate+noEvent(if gap>1.4*interval or draw>interval then 1 else 0);
    work=oldWork+draw;
    ready=noEvent(if elapsed>=600 then 1 else 0);
    budget=frames*interval;
    rate=budget/max(1,elapsed);
    overloaded=noEvent(if late>=3 and (rate<.94 or work>budget*.9) then 1 else 0);
    headroom=noEvent(if rate>=.97 and late<=1 and work<budget*.63 then oldSteady+elapsed else 0);
    scale=noEvent(if ready<=0 then prior else if overloaded>0 then max(.6,prior-.2)
      else if headroom>=6000 then min(1,prior+.1) else prior);
    changed=noEvent(if abs(scale-prior)>=.001 then 1 else 0);
    steady=noEvent(if ready<=0 then oldSteady else if changed>0 then 0 else headroom);
  end Resolution;

  model ShadowFit "Keep the shadow filter clear of the curved hull at grazing angles"
    input Real radius,size;
    output Real nearPlane,farPlane,bias,normalBias,lightDistance;
  equation
    nearPlane=.2;
    farPlane=max(115,radius*2.4);
    bias=-.00012*radius/27;
    normalBias=min(.045,3.4*radius/max(1,size));
    lightDistance=max(55,1.2*radius);
  end ShadowFit;

  model ShadowFocus "Follow the deck at close range and hold the walking route on a fixed texel grid"
    input Real distance_m,cruiser,overview,walking,routeRadius,anchorDistance;
    output Real radius,follow,anchor;
  protected
    Real deck,close;
    Ramp rails(value=distance_m,lower=8,upper=22);
    Ramp freeView(value=distance_m,lower=14,upper=30);
    Ramp away(value=anchorDistance,lower=close,upper=close+10);
  equation
    deck=noEvent(if cruiser>0 then 8+19*rails.fraction else 27);
    close=min(27,2-noEvent(floor(-routeRadius)));
    anchor=noEvent(if overview>0 then 1 else if walking>0 then 1-away.fraction else 0);
    follow=freeView.fraction;
    radius=noEvent(if overview>0 then min(64,max(18,anchorDistance*.66))
      else deck+anchor*(close-deck));
  end ShadowFocus;
  annotation(Documentation(info="<html>
<p>Use <code>Buffer</code> to adjust scene sampling independently of interface resolution. On
mobile the area budget is at most 420,000 pixels below detail level 2 and 900,000 otherwise,
before the final scale factor.</p>
</html>"));
end WaterQuality;
