partial model FlightCase "Game plant and the same stability augmentation as the interactive model"
  import Air = RumPakStd.Entities.F16;
  parameter Boolean reduced;
  input Real throttle=0.55;
  input Real aileronCommand=0;
  input Real elevatorCommand=-0.7588*Air.radiansPerDegree;
  input Real rudderCommand=0;
  Air.F16 plant(final useSurrogate=reduced,
    initialState=Air.Dynamics.launchState({-2100,195,910},1.66,190,0.04,0.04,0.55,Air.radiansPerDegree),
    throttle=throttle,aileronCommand=sas.command[1],
    elevatorCommand=sas.command[2],rudderCommand=sas.command[3]);
  Air.StabilityAugmentation sas(enable=1,airspeed=plant.state[1],wheelLoad=0,
    alpha=plant.state[2],bodyRate=plant.state[7:9],
    pilot={aileronCommand,elevatorCommand,rudderCommand});
  output Real state[16]=plant.state;
  output Real navigation[10]=plant.navigation;
  output Real force[3]=plant.bodyForce;
  output Real moment[3]=plant.bodyMoment;
end FlightCase;

model AdaptiveFlight
  extends FlightCase(final reduced=false);
end AdaptiveFlight;

model InteractiveFlight
  extends FlightCase(final reduced=false);
  annotation(__rumoca(Solver(FixedStep=0.02)),experiment(Solver="fixed-step"));
end InteractiveFlight;

model MatchedFlight
  extends FlightCase(final reduced=false);
  annotation(__rumoca(Solver(FixedStep=0.04)),experiment(Solver="fixed-step"));
end MatchedFlight;

model ControlledFlight
  extends FlightCase(final reduced=true);
  annotation(__rumoca(Solver(FixedStep=0.04)),experiment(Solver="fixed-step"));
end ControlledFlight;
