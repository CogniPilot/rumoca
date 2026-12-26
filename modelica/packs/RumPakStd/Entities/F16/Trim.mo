within RumPakStd.Entities.F16;
model Trim "Trim for specified airspeed, altitude, bank, flight path and Euler angle rates"
  parameter Boolean useSI=true annotation(Evaluate=true);
  final parameter Real foot=if useSI then metresPerFoot else 1;
  final parameter Real poundForce=if useSI then newtonsPerPoundForce else 1;
  final parameter Real degree=if useSI then radiansPerDegree else 1;
  parameter Dynamics.Airframe airframe(final foot=foot,final poundForce=poundForce,final degree=degree);
  parameter Real airspeed=502*foot;
  parameter Real altitude=0;
  parameter Real bank(unit="rad")=0;
  parameter Real flightPathAngle(unit="rad")=0;
  parameter Real eulerRate[3](each unit="rad/s")=zeros(3) "Roll, pitch, yaw angle rates";
  output Real state[16] "Operating state in the selected plant's coordinates";
  output Real controls[4] "Throttle, aileron, elevator, rudder";
  output Real stateRate[16] "Complete rate vector, including navigation";
  output Real controlMargin[4] "Normalized distance to each command limit in controls order";
  output Real commandMargin "Smallest normalized distance to a throttle or surface limit";

protected
  Real alpha(start=0.04);
  Real beta(start=0);
  Real pitch(start=0.04);
  Real throttle(start=0.15);
  Real aileron(start=0);
  Real elevator(start=-degree);
  Real rudder(start=0);
equation
  controls={throttle,aileron,elevator,rudder};
  state={airspeed,alpha,beta,bank,pitch,0,
    eulerRate[1]-sin(pitch)*eulerRate[3],
    cos(bank)*eulerRate[2]+sin(bank)*cos(pitch)*eulerRate[3],
    -sin(bank)*eulerRate[2]+cos(bank)*cos(pitch)*eulerRate[3],
    0,0,altitude,Dynamics.commandedPower(throttle),aileron,elevator,rudder};
  stateRate=Dynamics.rates(state,controls,Dynamics.flightLoads(state,airframe),airframe);
  stateRate[1:3]=zeros(3);
  stateRate[7:9]=zeros(3);
  stateRate[12]=airspeed*sin(flightPathAngle);
  controlMargin={min(throttle,1-throttle),1-abs(aileron)/(21.5*degree),
    1-abs(elevator)/(25*degree),1-abs(rudder)/(30*degree)};
  commandMargin=min(controlMargin);
  annotation(experiment(StopTime=0.1,Interval=0.1,Tolerance=1e-10));
end Trim;
