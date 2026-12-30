within RumPakStd.Entities.F16;
model FlightTracking "Low-fidelity game flight tracker and one prediction step for the circuit"
  input Real bank(unit="rad"), gamma(unit="rad"), speed(unit="m/s"), power;
  input Real bankRef(unit="rad"), gammaRef(unit="rad"), speedRef(unit="m/s");
  input Real throttle, gear, airbrake;
  input Real rollAction, pathAction, powerAction "Bounded corrections from the controller";
  output Real nextBank, nextGamma, nextSpeed, nextPower;
  output Real rollDelta, elevatorDelta, throttleDelta;
  output Real bankError, pathError, speedError, bankTarget, pathTarget, speedTarget;
  output Real powerGap, dragFraction, cost;
protected
  parameter Real step=0.2;
  Real target, drag, thrust, rate, loss;
equation
  bankError=min(2,max(-2,(bankRef-bank)/0.45));
  pathError=min(2,max(-2,(gammaRef-gamma)/0.065));
  speedError=min(2,max(-2,(speedRef-speed)/22));
  bankTarget=bankRef;
  pathTarget=gammaRef/0.22;
  speedTarget=(speed-150)/150;
  powerGap=throttle-power;
  dragFraction=max(gear,airbrake);
  rollDelta=-0.048*rollAction;
  elevatorDelta=-0.022*pathAction;
  throttleDelta=0.12*powerAction;
  // Local response of the closed inner loops over one decision interval.
  // The simulator always advances the full Flight model with the chosen controls.
  target=min(1,max(0,throttle+throttleDelta));
  nextPower=power+(1-exp(-step/0.95))*(target-power);
  nextBank=bank+step*min(1.1,max(-1.1,1.6*(bankRef-bank-rollDelta/0.33)));
  rate=(gammaRef-gamma-elevatorDelta/1.34)/0.93;
  nextGamma=gamma+step*min(0.31,max(-0.31,rate));
  drag=0.000058*speed*speed*(1+0.45*gear+0.9*airbrake)
    +0.93/(max(0.36,cos(nextBank)*cos(nextBank)));
  thrust=0.21+6.85*nextPower+8.7*max(0,nextPower-0.72);
  nextSpeed=max(0,speed+step*(thrust-drag-9.81*sin(nextGamma)));
  loss=0.08*(rollAction^2+pathAction^2)+0.035*powerAction^2;
  cost=bankError^2+pathError^2+0.55*speedError^2+loss;
  annotation(Documentation(info="<html><p>Low-fidelity model for game purposes only.
  Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.
  This local response approximation scores candidate control sequences. It has no ground dynamics.</p></html>"));
end FlightTracking;
