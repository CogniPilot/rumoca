within RumPakStd.Entities.F16;
model NonlinearFlightControl "Receding-horizon body-rate control for piloted simulation"
  parameter Dynamics.Airframe airframe(final foot=metresPerFoot,
    final poundForce=newtonsPerPoundForce,final degree=radiansPerDegree);
  parameter Real trimElevator(unit="rad")=-0.7588*radiansPerDegree;
  input Real enabled(min=0,max=1);
  input Real state[16];
  input Real throttle;
  input Real pilot[3];
  input Real fallback[3] "Surface commands from the SAS";
  output Real command[3];
  output Real referenceRate[3](each unit="rad/s");
  output Real authority(start=0,fixed=true);
protected
  constant Real period(unit="s")=0.06;
  constant Real omega[3](each unit="rad/s")={5,3,4};
  constant Real damping[3]={0.85,0.8,0.9};
  Real acceleration[3](each start=0,each fixed=true);
  Real idealRate[3](each start=0,each fixed=true);
  Real target[3];
  Real turn;
  Real available;
  discrete Real selected[3](each start=0,each fixed=true);

  function rollout
    input Real start[16], reference[3], rateChange[3], target[3], throttle;
    input Real plan[6];
    input Dynamics.Airframe aircraft;
    output Real cost;
  protected
    constant Real dt=0.03;
    Real x[16], rate[3], change[3], surface[3], error[3], alphaMargin;
  algorithm
    x:=start;
    rate:=reference;
    change:=rateChange;
    cost:=0;
    for k in 1:12 loop
      surface:=if k<=6 then plan[1:3] else plan[4:6];
      x:=x+dt*Dynamics.rates(x,cat(1,{throttle},surface),Dynamics.flightLoads(x,aircraft),aircraft);
      rate:=rate+dt*change;
      change:=change+dt*(omega .^ 2 .*(target-rate)-2*damping .* omega .*change);
      error:=x[7:9]-rate;
      alphaMargin:=max(0,abs(x[2])-0.23);
      cost:=cost+error[1]^2+4*error[2]^2+2*error[3]^2+
        2*(x[3]-max(-0.04,min(0.04,target[3]-reference[3])))^2+
        20*alphaMargin^2+0.10*(surface-x[14:16])*(surface-x[14:16]);
    end for;
    cost:=cost+2*(error[1]^2+4*error[2]^2+2*error[3]^2);
  end rollout;

  function optimize
    input Real state[16], reference[3], rateChange[3], target[3], throttle, seed[3];
    input Dynamics.Airframe aircraft;
    output Real surface[3];
  protected
    Real plan[6], trial[6], limits[6], radius, best, lowerCost, upperCost;
    Integer axis;
  algorithm
    plan:=cat(1,seed,seed);
    limits:=radiansPerDegree*{21.5,25,30,21.5,25,30};
    best:=rollout(state,reference,rateChange,target,throttle,plan,aircraft);
    for move in 1:12 loop
      axis:=1+mod(move-1,6);
      radius:=max(0,min((if move<=6 then 4 else 1.5)*radiansPerDegree,limits[axis]-abs(plan[axis])));
      trial:=plan;
      trial[axis]:=plan[axis]-radius;
      lowerCost:=rollout(state,reference,rateChange,target,throttle,trial,aircraft);
      trial[axis]:=plan[axis]+radius;
      upperCost:=rollout(state,reference,rateChange,target,throttle,trial,aircraft);
      (plan,best):=Rumoca.Control.Mpc.selectCoordinateStep(plan,radius,best,lowerCost,upperCost,axis);
    end for;
    surface:=plan[1:3];
  end optimize;
equation
  turn=9.80665*tan(noEvent(max(-1.05,min(1.05,state[4]))))*cos(state[5])/noEvent(max(70,state[1]));
  target={-4*pilot[1],-1.3*(pilot[2]-trimElevator)+turn*sin(state[4]),
    -0.8*pilot[3]+turn*cos(state[4])};
  der(idealRate)=acceleration;
  der(acceleration)=omega .^ 2 .*(target-idealRate)-2*damping .* omega .*acceleration;
  referenceRate=idealRate;
  available=noEvent(min(1,max(0,(state[1]-75)/15))*min(1,max(0,(0.5-abs(state[2]))/0.15))*
    min(1,max(0,(1.15-abs(state[5]))/0.2)));
  der(authority)=(enabled*available-authority)/0.30;
  command=fallback+authority*(selected-fallback);
  when sample(period,period) then
    selected=if enabled*available>0.05 then
      optimize(state,idealRate,acceleration,target,throttle,fallback,airframe) else fallback;
  end when;
  annotation(Documentation(info="<html><p>The pilot's three axis inputs drive a damped reference
  response. The optimizer predicts motion and rate-limited surface travel using the same
  nonlinear aerodynamics as the plant. It adjusts two groups of surface commands over
  0.36 s and applies the first group. A coordinated-turn yaw-rate reference and a
  sideslip penalty reduce the need for pedal input in turns. Throttle is pilot controlled.</p></html>"));
end NonlinearFlightControl;
