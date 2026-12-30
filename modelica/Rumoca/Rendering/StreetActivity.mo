// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model StreetActivity "Street-level ambient traffic and pedestrian occupancy"
  input Real walk,arterial,built,grade,length;
  input Real speedDraw,positionDraw "Unit interval draws frozen per actor";
  output Real eligible,speed,offset;
  model Prior "Synthetic occupancy examples for the two actor classes"
    input Real walker,main,frontage,slope,daytime;
    output Real target,iterations;
  protected
    Real business,residential;
  equation
    iterations = 4800;
    business = 0.20+0.47*frontage+0.17*main;
    residential = 0.36+0.18*frontage+0.32*main;
    target = min(0.94,max(0.025,((1-walker)*residential+walker*business)
      *(0.51+0.49*daytime-0.26*walker*(1-daytime))*(1-0.43*slope)));
  end Prior;

  model Neuron "One tanh hidden unit and its cross-entropy gradient update"
    input Real walk,arterial,built,grade,daylight;
    input Real w1,w2,w3,w4,w5,bias,decoder,step;
    output Real signal,n1,n2,n3,n4,n5,nextBias,nextDecoder;
  protected
    Real hidden,delta;
  equation
    hidden=tanh(walk*w1+arterial*w2+built*w3+grade*w4+daylight*w5+bias);
    signal=decoder*hidden;
    delta=step*decoder*(1-hidden^2);
    n1=w1+delta*walk;
    n2=w2+delta*arterial;
    n3=w3+delta*built;
    n4=w4+delta*grade;
    n5=w5+delta*daylight;
    nextBias=bias+delta;
    nextDecoder=decoder+step*hidden;
  end Neuron;

  model Readout "Bernoulli probability for a frozen route at one light level"
    input Real a,b,c,d,bias,target,iteration;
    output Real probability,step,nextBias;
  equation
    probability=1/(1+exp(-bias-a-b-c-d));
    step=0.11*(target-probability)/(1+iteration/2400);
    nextBias=bias+step;
  end Readout;

  model Context "Normalize route observations for the training domain"
    input Real nearby,peakGrade,gradeLimit;
    output Real built,grade;
  equation
    built=min(1,nearby/18);
    grade=min(1,peakGrade/gradeLimit);
  end Context;

  model Driver "Driver traits attached to a persistent pair on a closed street route"
    input Real id,speed,draw,length,clearRun;
    output Real pass,partner,gap,laps,pace,companion;
  equation
    pass=noEvent(if clearRun>=66 then 1 else 0);
    partner=noEvent(if pass>0 or (length>=270 and draw<0.38) then 1 else 0);
    gap=min(7.8,4.9+0.18*speed+1.5*draw);
    laps=1+pass;
    pace=0.9+0.21*draw;
    companion=noEvent(if id<2147483648 then id+2147483648 else id-2147483648);
  end Driver;

  model Corridor "Observe the straight, marked same-direction lane next to the route"
    input Real width,alignment,bend,conflict;
    output Real usable,delay,lateral;
  equation
    // StreetProfile.Marking places a white divider on this road class at 6.6 m.
    usable=noEvent(if width>=6.6 and alignment>0.987 and bend>0.986 and conflict<0.5 then 1 else 0);
    lateral=max(0,0.75*(width-0.45)-1.7);
    delay=1+0.79*min(1,3.8*max(0,1-bend))+0.21*conflict;
  end Corridor;

  model KinematicVehicle "Traffic actor sampled by a shared clock, with no rigid-body solver"
    input Real station,elapsed,lap,passing,member,gap,pace,passStart,clearRun,lateral,length;
    output Real stamp,right;
  protected
    Real f,lead,merge,window,enter,leave,order,driver,slide,following,swap;
  equation
    f=min(1,max(0,(station-passStart)/max(1,clearRun)));
    enter=min(1,max(0,(f-0.05)/0.27));
    leave=min(1,max(0,(0.95-f)/0.27));
    window=enter*enter*(3-2*enter)*leave*leave*(3-2*leave);
    merge=min(1,max(0,(f-0.11)/0.78));
    swap=merge^2*(3-2*merge);
    order=(1-2*lap)*(1-2*member);
    // Both vehicles share the same section clock. The trailing driver uses
    // the passing lane before the headway closes, and stays out until clear.
    lead=order*gap*(1-2*swap);
    driver=0.5*(order+1);
    slide=window*(1-driver);
    following=gap*(1-2*member)*(1+0.14*sin(0.034*station+pace)*sin(3.141592653589793*station/max(length,1)));
    stamp=elapsed+noEvent(if passing>0 then lead else following);
    right=noEvent(if passing>0 then lateral*slide else 0);
  end KinematicVehicle;

  model Section "Road-relative tracks and sampling bounds in metres"
    input Real halfRoad,curbWidth,walkWidth;
    output Real lane,innerWalk,outerWalk,turn,station,maxGrade,radius,capacity;
  equation
    lane = min(1.70,0.4*halfRoad);
    innerWalk = halfRoad+curbWidth+0.52*(walkWidth-curbWidth);
    outerWalk = halfRoad+curbWidth+0.76*(walkWidth-curbWidth);
    turn = 4.0;
    station = 2.3;
    maxGrade = 0.135;
    radius = 60;
    capacity = 120;
  end Section;
equation
  eligible = noEvent(if walk>0 then (if length>=45 and length<=460 then 1 else 0)
    else (if length>=170 and length<=1400 then 1 else 0));
  speed = noEvent(if walk>0 then 1.02+0.62*speedDraw
    else 4.9+1.75*arterial+1.95*speedDraw-0.8*built-0.65*grade);
  offset = length*positionDraw;
  annotation(Documentation(info="<html><p>The network is trained on synthetic activity priors. Its inputs describe actor class, road class, frontage density, relative slope and daylight. These probabilities are for scenery variation, not traffic counts, pedestrian detections or a safety model.</p></html>"));
end StreetActivity;
