within RumPakStd.Entities.F16;
package Dynamics "Aerodynamic, engine, actuator, and flight equations"

  record Airframe "Properties in the selected plant's native units"
    parameter Real foot=1 "One foot expressed in the selected length unit";
    parameter Real poundForce=1 "One pound-force expressed in the selected force unit";
    parameter Real degree=1 "One degree expressed in the selected control-surface angle unit";
    parameter Real area=300*foot^2;
    parameter Real span=30*foot;
    parameter Real chord=11.32*foot;
    parameter Real gravity=32.17*foot;
    parameter Real weight=20490.446*poundForce "Weight force";
    parameter Real referenceCG=0.35 "Fraction of chord";
    parameter Real centreOfGravity=0.35 "Fraction of chord";
    parameter Real engineMomentum=160*poundForce*foot;
    parameter Real windmillingDragCoefficient=0.007 "Clean engine-out drag increment calibrated near 7 deg angle of attack";
    parameter Real gearDragCoefficient=0.018 "Estimated full gear drag increment";
    parameter Real flapDragCoefficient=0.012 "Estimated full flap drag increment";
    parameter Real flapLiftCoefficient=0.12 "Estimated full flap lift increment";
    parameter Real inertiaX=9496*poundForce*foot;
    parameter Real inertiaY=55814*poundForce*foot;
    parameter Real inertiaZ=63100*poundForce*foot;
    parameter Real inertiaXZ=982*poundForce*foot;
  end Airframe;

  function flightLoads "Body forward, right, down forces and roll, pitch, yaw moments"
    input Real x[16];
    input Airframe p;
    input Real propulsionFraction(min=0,max=1)=1 "Available engine thrust fraction";
    input Boolean includeGravity=true "Include weight in the aircraft body frame";
    input Real loss[5]=zeros(5) "Fraction lost on left/right wings, left/right stabilators and fin";
    input Real gear=0;
    input Real flap=0;
    input Real speedBrake(unit="rad")=0;
    input Boolean reduced=false "Use the direct near-trim sideslip lookup for the reduced plant";
    output Real load[6] "Includes gravity and propulsion";
  protected
    Real alpha=x[2]/radiansPerDegree;
    Real beta=x[3]/radiansPerDegree;
    Real wings=1-0.5*(loss[1]+loss[2]);
    Real tail=1-0.5*(loss[3]+loss[4]);
    Real fin=1-loss[5];
    Real wingLift,tailLift,lostLift,rollLift;
    Real aileron=x[14]/p.degree/20*wings;
    Real elevator=x[15]/p.degree;
    Real rudder=x[16]/p.degree/30*fin;
    Real altitudeFeet=x[12]/p.foot;
    Real temperatureFactor=1-0.703e-5*altitudeFeet;
    Real temperatureRankine=if altitudeFeet>35000 then 390 else 519*temperatureFactor;
    Real density=2.377e-3*(p.poundForce/p.foot^4)*temperatureFactor^4.14;
    Real mach=x[1]/(p.foot*sqrt(1.4*1716.3*temperatureRankine));
    Real qs=0.5*density*x[1]^2*p.area;
    Real qsb=qs*p.span;
    Real weight=if includeGravity then p.weight else 0;
    Real brakeDrag=speedBrake*min(0.20,max(0.010,0.010+0.60*x[2]))
      "Approximate drag increment for the paired clamshells";
    Real drag=qs*(brakeDrag+p.windmillingDragCoefficient*(1-propulsionFraction)
      +gear*p.gearDragCoefficient+wings*flap*p.flapDragCoefficient);
    Real b2v=if x[1]>0 then p.span*(0.5/x[1]) else 0;
    Real cq=if x[1]>0 then p.chord*x[8]*(0.5/x[1]) else 0;
    Real cg=p.referenceCG-p.centreOfGravity;
    Integer i,j,kAbs,kBeta;
    Real a,e,bAbs,b;
    Real direction=if beta<0 then -1 else 1;
    Real damp[9];
    Real cx,cy,cz,cl,cm,cn;
  algorithm
    (i,a):=interval(Tables.alphaGrid,alpha);
    (j,e):=interval(Tables.elevatorGrid,elevator);
    // All six lateral tables share two sideslip grids. Near trim only
    // the central cells can be active, so the reduced plant skips both searches.
    if reduced and abs(beta)<=10 then
      kAbs:=if abs(beta)<5 then 1 else 2;
      kBeta:=if beta<0 then 3 else 4;
      bAbs:=(abs(beta)-Tables.absoluteBetaGrid[kAbs])/5;
      b:=(beta-Tables.betaGrid[kBeta])/10;
    else
      (kAbs,bAbs):=interval(Tables.absoluteBetaGrid,abs(beta));
      (kBeta,b):=interval(Tables.betaGrid,beta);
    end if;
    for k in 1:9 loop
      damp[k]:=(1-a)*Tables.damping[k,i]+a*Tables.damping[k,i+1];
    end for;
    cx:=interpolate(Tables.Cx,i,a,j,e)+cq*damp[1];
    cy:=-0.02*beta+0.021*aileron+0.086*rudder
      +b2v*(damp[2]*x[9]+damp[3]*x[7]);
    cz:=((1-a)*Tables.Cz[i]+a*Tables.Cz[i+1])*(1-(beta/57.3)^2)
      -0.19*elevator/25+cq*damp[4];
    cl:=direction*interpolate(Tables.Cl,i,a,kAbs,bAbs)
      +interpolate(Tables.DlDa,i,a,kBeta,b)*aileron
      +interpolate(Tables.DlDr,i,a,kBeta,b)*rudder
      +b2v*(damp[5]*x[9]+damp[6]*x[7]);
    cm:=interpolate(Tables.Cm,i,a,j,e)+cq*damp[7]+cz*cg;
    cn:=direction*interpolate(Tables.Cn,i,a,kAbs,bAbs)
      +interpolate(Tables.DnDa,i,a,kBeta,b)*aileron
      +interpolate(Tables.DnDr,i,a,kBeta,b)*rudder
      +b2v*(damp[8]*x[9]+damp[9]*x[7])-cy*cg*p.chord/p.span;
    // Partition the intact resultant only when a surface is compromised.
    // Lift is perpendicular to the body XZ air velocity, with FRD roll arms.
    if wings<1 or tail<1 or fin<1 then
      cx:=cx+(1-tail)*(table(Tables.alphaGrid,Tables.elevatorGrid,Tables.Cx,alpha,0)-cx);
      wingLift:=0.80*(table(Tables.alphaGrid,Tables.elevatorGrid,Tables.Cx,alpha,0)*sin(x[2])
        -(cz+0.19*elevator/25-cq*damp[4])*cos(x[2]));
      tailLift:=0.08*wingLift+0.19*elevator/25-cq*damp[4];
      lostLift:=(1-wings+0.08*(1-tail))*wingLift;
      rollLift:=0.5*(0.22*wingLift*(loss[2]-loss[1])+0.16*tailLift*(loss[4]-loss[3]));
      cx:=cx-lostLift*sin(x[2]);
      cz:=cz+lostLift*cos(x[2])+(1-tail)*(0.19*elevator/25-cq*damp[4]);
      cl:=cl+rollLift*cos(x[2])-(1-wings)*b2v*damp[6]*x[7];
      cm:=cm+(1-tail)*(table(Tables.alphaGrid,Tables.elevatorGrid,Tables.Cm,alpha,0)-cm
        +0.08*wingLift*5.6*p.foot/p.chord);
      cy:=cy*(0.25+0.75*fin);
      cn:=cn*(0.15+0.85*fin)+rollLift*sin(x[2]);
    end if;
    cx:=cx+wings*flap*p.flapLiftCoefficient*sin(x[2]);
    cz:=cz-wings*flap*p.flapLiftCoefficient*cos(x[2]);
    load:={
      -weight*sin(x[5])+qs*cx+propulsionFraction*p.poundForce*thrust(x[13],altitudeFeet,mach)
        -drag*cos(x[2])*cos(x[3]),
      weight*cos(x[5])*sin(x[4])+qs*cy-drag*sin(x[3]),
      weight*cos(x[5])*cos(x[4])+qs*cz-drag*sin(x[2])*cos(x[3]),
      qsb*cl,qs*p.chord*cm-x[9]*p.engineMomentum,qsb*cn+x[8]*p.engineMomentum};
  end flightLoads;

  function rates "Wind-axis, orientation, navigation, engine and actuator rates"
    input Real x[16];
    input Real controls[4] "Throttle, aileron, elevator, rudder";
    input Real load[6];
    input Airframe p;
    input Real authority[3]=ones(3);
    output Real dx[16];
  protected
    Real vt=x[1];
    Real cBeta=cos(x[3]);
    Real u=vt*cos(x[2])*cBeta;
    Real v=vt*sin(x[3]);
    Real w=vt*sin(x[2])*cBeta;
    Real uwSquared=u^2+w^2;
    Real acceleration[3];
  algorithm
    dx:=bodyRates(x,{u,v,w},controls,load,p,authority);
    acceleration:=dx[1:3];
    dx[1]:=(u*acceleration[1]+v*acceleration[2]+w*acceleration[3])/vt;
    dx[2]:=(u*acceleration[3]-w*acceleration[1])/uwSquared;
    dx[3]:=(vt*acceleration[2]-v*dx[1])*cBeta/uwSquared;
  end rates;

  function angularAcceleration "Centre-of-mass angular acceleration for the XZ inertia tensor"
    input Real omega[3];
    input Real moment[3];
    input Airframe p;
    output Real rate[3];
  protected
    Real rollRate=omega[1],pitchRate=omega[2],yawRate=omega[3];
    Real iXZ2=p.inertiaXZ^2;
    Real determinant=p.inertiaX*p.inertiaZ-iXZ2;
    Real pq=rollRate*pitchRate;
    Real qr=pitchRate*yawRate;
  algorithm
    rate[1]:=(p.inertiaXZ*(p.inertiaX-p.inertiaY+p.inertiaZ)*pq
      -(p.inertiaZ*(p.inertiaZ-p.inertiaY)+iXZ2)*qr
      +p.inertiaZ*moment[1]+p.inertiaXZ*moment[3])/determinant;
    rate[2]:=((p.inertiaZ-p.inertiaX)*rollRate*yawRate
      -p.inertiaXZ*(rollRate^2-yawRate^2)+moment[2])/p.inertiaY;
    rate[3]:=((p.inertiaX*(p.inertiaX-p.inertiaY)+iXZ2)*pq
      -p.inertiaXZ*(p.inertiaX-p.inertiaY+p.inertiaZ)*qr
      +p.inertiaXZ*moment[1]+p.inertiaX*moment[3])/determinant;
  end angularAcceleration;

  function bodyRates "Cartesian body-velocity rates with the same aircraft equations"
    input Real x[16];
    input Real velocity[3] "Forward, right, down body velocity";
    input Real controls[4];
    input Real load[6];
    input Airframe p;
    input Real authority[3]=ones(3);
    output Real dx[16];
  protected
    Real u=velocity[1],v=velocity[2],w=velocity[3];
    Real sPhi=sin(x[4]);
    Real cPhi=cos(x[4]);
    Real sTheta=sin(x[5]);
    Real cTheta=cos(x[5]);
    Real sPsi=sin(x[6]);
    Real cPsi=cos(x[6]);
    Real rollRate=x[7];
    Real pitchRate=x[8];
    Real yawRate=x[9];
    Real mass=p.weight/p.gravity;
    Real du=yawRate*v-pitchRate*w+load[1]/mass;
    Real dv=rollRate*w-yawRate*u+load[2]/mass;
    Real dw=pitchRate*u-rollRate*v+load[3]/mass;
    Real rotatingPitch=pitchRate*sPhi+yawRate*cPhi;
  algorithm
    dx[1:3]:={du,dv,dw};
    dx[4]:=rollRate+(sTheta/cTheta)*rotatingPitch;
    dx[5]:=pitchRate*cPhi-yawRate*sPhi;
    dx[6]:=rotatingPitch/cTheta;
    dx[7:9]:=angularAcceleration(x[7:9],load[4:6],p);
    dx[10]:=u*(cTheta*cPsi)+v*(sPhi*cPsi*sTheta-cPhi*sPsi)
      +w*(cPhi*sTheta*cPsi+sPhi*sPsi);
    dx[11]:=u*(cTheta*sPsi)+v*(sPhi*sPsi*sTheta+cPhi*cPsi)
      +w*(cPhi*sTheta*sPsi-sPhi*cPsi);
    dx[12]:=u*sTheta-v*(sPhi*cTheta)-w*(cPhi*cTheta);
    dx[13:16]:=actuatorRates(x[13:16],controls,p,authority);
  end bodyRates;

  function actuatorRates "Shared engine spool and control surface rates"
    input Real states[4];
    input Real controls[4];
    input Airframe p;
    input Real authority[3]=ones(3);
    output Real rates[4];
  algorithm
    rates:={powerRate(states[1],commandedPower(controls[1])),
      min(1,max(0,authority[1]))*actuatorRate(controls[2],states[2],21.5*p.degree,60*p.degree),
      min(1,max(0,authority[2]))*actuatorRate(controls[3],states[3],25*p.degree,60*p.degree),
      min(1,max(0,authority[3]))*actuatorRate(controls[4],states[4],30*p.degree,60*p.degree)};
  end actuatorRates;

  function commandedPower
    input Real throttle;
    output Real power "Percent";
  algorithm
    power:=if throttle<0.77 then 64.94*throttle else 217.38*throttle-117.38;
  end commandedPower;

  function launchState "Initialize the plant from an east, north, altitude position in the plant's length units"
    input Real position[3];
    input Real heading;
    input Real airspeed;
    input Real incidence;
    input Real pitch;
    input Real throttle;
    input Real degree;
    output Real state[16];
  algorithm
    state:={airspeed,incidence,0,0,pitch,heading,0,0,0,position[2],position[1],position[3],
      commandedPower(throttle),0,-0.7588*degree,0};
  end launchState;

  function thrust "Tabulated propulsion force in pounds-force"
    input Real power,altitudeFeet,mach;
    output Real force;
  protected
    Real military=table(Tables.altitudeGridFeet,Tables.machGrid,Tables.thrustMilitary,altitudeFeet,mach);
    Real endForce;
  algorithm
    if power<50 then
      endForce:=table(Tables.altitudeGridFeet,Tables.machGrid,Tables.thrustIdle,altitudeFeet,mach);
      force:=endForce+(military-endForce)*power*0.02;
    else
      endForce:=table(Tables.altitudeGridFeet,Tables.machGrid,Tables.thrustMaximum,altitudeFeet,mach);
      force:=military+(endForce-military)*(power-50)*0.02;
    end if;
  end thrust;

protected
  function interval "Find the interpolation segment, extending the end segments"
    input Real grid[:];
    input Real x;
    output Integer i;
    output Real a;
  algorithm
    i:=1;
    for k in 2:size(grid,1)-1 loop
      if x>=grid[k] then
        i:=k;
      end if;
    end for;
    a:=(x-grid[i])/(grid[i+1]-grid[i]);
  end interval;

  function table "Bilinear lookup with the same end extrapolation as CasADi"
    input Real xGrid[:],yGrid[:];
    input Real values[size(yGrid,1),size(xGrid,1)];
    input Real x,y;
    output Real value;
  protected
    Integer i,j;
    Real a,b;
  algorithm
    (i,a):=interval(xGrid,x);
    (j,b):=interval(yGrid,y);
    value:=interpolate(values,i,a,j,b);
  end table;

  function interpolate "Bilinear table value at a precomputed pair of intervals"
    input Real values[:,:];
    input Integer i;
    input Real a;
    input Integer j;
    input Real b;
    output Real value;
  algorithm
    value:=(1-b)*((1-a)*values[j,i]+a*values[j,i+1])
      +b*((1-a)*values[j+1,i]+a*values[j+1,i+1]);
  end interpolate;

  function powerRate
    input Real power,command;
    output Real rate;
  protected
    Real target=if command>50 then (if power>50 then command else 60)
      else (if power>50 then 40 else command);
    Real delta=target-power;
    Real inverseTime=if power>50 then 5 else
      (if delta<25 then 1 elseif delta>50 then 0.1 else 1.9-0.036*delta);
  algorithm
    rate:=inverseTime*delta;
  end powerRate;

  function actuatorRate
    input Real command,position,positionLimit,rateLimit;
    output Real rate;
  protected
    Real limitedPosition=min(max(position,-positionLimit),positionLimit);
    Real freeRate=20.202*(command-limitedPosition);
  algorithm
    rate:=min(max(freeRate,-rateLimit),rateLimit);
  end actuatorRate;
end Dynamics;
