within Rumoca.Systems.GroundVehicle.Defender110;
model Drive "Defender110 driven through simulation inputs in a chosen world"
  extends Rumoca.Simulation.Scenario(
    redeclare model PlatformType = System(drive=drive,brake=brake,steering=steering,boost=boost,
      reverseRequest=reverseRequest));
  input Real drive=0 "Accelerator pedal, 0 to 1";
  input Real brake=0 "Brake pedal, 0 to 1";
  input Real steering=0 "Steering wheel, -1 full left to 1 full right";
  input Real boost=0 "Share of the remaining engine torque, 0 to 1";
  input Real reverseRequest=0 "Above 0.5 selects reverse once the vehicle has stopped";
  output Real chassisENU[3](each unit="m")=system.plant.chassisENU "Body origin";
  output Real attitude[3](each unit="rad")=system.plant.attitude "Heading clockwise from north, pitch and roll";
  output Real wheelsENU[4,3](each unit="m")=system.plant.wheelsENU "Front left, front right, rear left and rear right wheel centers";
  output Real wheelSpin[4](each unit="rad")=system.plant.wheelSpin;
  output Real wheelSteer[2](each unit="rad")=system.plant.wheelSteer "Front left and front right";
  output Real speed(unit="m/s")=system.plant.state[4] "Negative in reverse";
  output Real engineRPM=system.plant.engineRPM;
  output Real gear=system.plant.gear "-1 in reverse";
  output Real braking=system.plant.braking;
  annotation(Documentation(info="<html><p>Redeclare Environment to place the vehicle in a world; the default is level ground. A simulation host sets the driver inputs each step and reads the outputs to draw the vehicle.</p></html>"));
end Drive;
