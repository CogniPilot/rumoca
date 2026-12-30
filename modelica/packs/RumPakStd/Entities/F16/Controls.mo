within RumPakStd.Entities.F16;
model Controls "Flight commands and readouts for the F-16"
  import Rumoca.GUI.Control;
  import Rumoca.GUI.Page;
  import Rumoca.GUI.Readout;
  import Rumoca.GUI.OptionalReadout;
  parameter Page flightPage(bankName="Flight",heading="Flight controls");
  parameter Page airframePage(bankName="Airframe",heading="Airframe and brakes");
  parameter Page holdPage(bankName="Autopilot",heading="Stability and autopilot");
  parameter Page systemsPage(bankName="Systems",heading="Lights and radio");
  parameter Page trimPage(bankName="Trim",heading="Trim",detail="Hold Shift while adjusting a flight control to trim that axis.");
  parameter Control throttle(bank="Flight", lowLabel="Idle", highLabel="Full", alternate="PadLeftUp", negativeAlternate="PadLeftDown", id="throttle", label="Throttle", gesture="ramp", initialReadout="throttle", key="KeyW", negativeKey="KeyS", gain=0.25, inhibitedBy="engineCutoffCommand");
  parameter Control roll(bank="Flight", lowLabel="Right", highLabel="Left", alternate="PadRightLeft", negativeAlternate="PadRightRight", id="aileronCommand", label="Bank left or right", gesture="axis", key="ArrowLeft", negativeKey="ArrowRight",positiveLeft=true, displayUnit="deg", gain=10);
  parameter Control pitch(bank="Flight", lowLabel="Up", highLabel="Down", alternate="PadRightUp", negativeAlternate="PadRightDown", id="elevatorCommand", label="Pitch down or up", gesture="axis", key="ArrowUp", negativeKey="ArrowDown", displayUnit="deg", gain=8, neutral=-0.7588);
  parameter Control yaw(bank="Flight", lowLabel="Right", highLabel="Left", alternate="PadLeftLeft", negativeAlternate="PadLeftRight", id="rudderCommand", label="Rudder left or right", gesture="axis", key="KeyA", negativeKey="KeyD",positiveLeft=true, displayUnit="deg", gain=8);
  parameter Control alternateFlaps(bank="Airframe", id="flapCommand", label="Alternate flaps", activeLabel="Alternate flaps (F)", key="KeyF",
    lowLabel="Flaps auto", highLabel="ALT FLAPS EXT");
  parameter Rumoca.GUI.CommandLimit canopyLimit(commandId="canopyCommand",
    watchOutput="calibratedAirspeed",maximum=36.01111111111111,rejectionOutput="overSpeedAlert");
  parameter Rumoca.GUI.CommandLimit gearLimit(commandId="gearCommand",
    watchOutput="calibratedAirspeed",maximum=154.33333333333334,rejectionOutput="overSpeedAlert");
  parameter Rumoca.GUI.CommandLimit gearMach(commandId="gearCommand",
    watchOutput="mach",maximum=0.65,rejectionOutput="overSpeedAlert");
  parameter Rumoca.GUI.CommandLimit weightOnWheels(commandId="gearCommand",
    switchingOn=false,watchOutput="wheelLoad",maximum=4000);
  parameter Control gear(bank="Airframe", alternate="PadY", id="gearCommand", label="Landing gear", activeLabel="Gear down (G)", key="KeyG", neutral=1, initialReadout="landingGearExtension",
    lowLabel="up", highLabel="down");
  parameter Control canopy(bank="Airframe", alternate="PadX", id="canopyCommand", label="Canopy", key="KeyC");
  parameter Control brakes(bank="Airframe", alternate="PadA", id="brakeCommand", label="Wheel brakes", activeLabel="Brakes (B)", gesture="hold", key="Space", latch="KeyB", padLatch="PadB", parked=true, initialReadout="launchParked",
    latchLabel="Parking brake", lowLabel="Set parking brake", highLabel="Release parking brake");
  parameter Control speedBrakes(bank="Airframe", alternate="PadA", id="speedBrakeCommand", label="Speed brakes", activeLabel="Speed brakes", gesture="hold", key="Space");
  parameter Control stability(bank="Autopilot", id="sasCommand", label="Stability augmentation", key="KeyX", neutral=1,
    lowLabel="Off", highLabel="SAS");
  parameter Control hold(bank="Autopilot", id="autopilotCommand", label="Heading and altitude hold", key="KeyK",
    requiresInput="sasCommand", confirmedBy="autopilotEngaged");
  parameter Control headingHold(bank="Autopilot", id="headingHoldCommand", optional=true, label="Heading hold", key="KeyJ",
    requiresInput="sasCommand", inhibitedBy="autopilotCommand", confirmedBy="headingHoldActive");
  parameter Control altitudeHold(bank="Autopilot", id="altitudeHoldCommand", optional=true, label="Altitude hold", key="KeyY",
    requiresInput="sasCommand", inhibitedBy="autopilotCommand", confirmedBy="altitudeHoldActive");
  parameter Control tower(bank="Systems", alternate="PadUp", id="towerRequest", optional=true, label="Contact Lafayette Tower", gesture="count", key="KeyT");
  parameter Control lights(bank="Systems", id="exteriorLightCommand", label="Exterior lights", key="KeyL", neutral=1);
  parameter Control navigation(bank="Systems", id="positionLightCommand", label="Navigation lights", key="KeyN", neutral=1);
  parameter Control strobes(bank="Systems", id="strobeCommand", label="Strobe lights", key="KeyZ", neutral=1);
  parameter Control recognition(bank="Systems", id="recognitionCommand", label="Recognition lights", key="KeyU", neutral=1);
  parameter Control fuelLoad(bank="Airframe", id="fuelServiceRequest", optional=true, label="Fuel 50/100% (parked, engine off)", gesture="count", key="KeyO");
  parameter Control engine(bank="Flight", alternate="PadLeftStick", id="engineCutoffCommand", label="Engine cutoff", activeLabel="Engine off (E)", key="KeyE", parked=true, initialReadout="launchParked",
    lowLabel="Stop engine", highLabel="Start engine");
  parameter Control pitchTrim(bank="Trim", alternate="PadRightUp", negativeAlternate="PadRightDown", id="elevatorTrim", label="Pitch trim", lowLabel="Up", highLabel="Down", gesture="trim", key="ArrowUp", negativeKey="ArrowDown", displayUnit="deg", gain=0.1, limit=5);
  parameter Control rollTrim(bank="Trim", alternate="PadRightLeft", negativeAlternate="PadRightRight", id="aileronTrim", label="Roll trim", lowLabel="Right", highLabel="Left", gesture="trim", key="ArrowLeft", negativeKey="ArrowRight",positiveLeft=true, displayUnit="deg", gain=0.1, limit=5);
  parameter Control yawTrim(bank="Trim", id="rudderTrim", label="Yaw trim", lowLabel="Right", highLabel="Left", gesture="trim", key="KeyA", negativeKey="KeyD",positiveLeft=true, displayUnit="deg", gain=0.1, limit=5);
  parameter OptionalReadout panelSasCommand(outputName="sasCommand", label="");
  parameter OptionalReadout panelEngineCutoffCommand(outputName="engineCutoffCommand", label="");
  parameter OptionalReadout panelFlightPathAngle(outputName="flightPathAngle", label="");
  parameter OptionalReadout panelAngleOfAttack(outputName="angleOfAttack", label="");
  parameter OptionalReadout panelSpeedBrakeCommand(outputName="speedBrakeCommand", label="");
  parameter OptionalReadout panelFlapCommand(outputName="flapCommand", label="");
  parameter OptionalReadout panelGearCommand(outputName="gearCommand", label="");
  parameter OptionalReadout panelCanopyCommand(outputName="canopyCommand", label="");
  parameter Readout speed(outputName="airspeed", label="Airspeed", factor=1.94384449244, displayUnit="KTAS");
  parameter Readout altitude(outputName="altitudeMSL", label="Altitude", factor=3.280839895, displayUnit="ft MSL");
  parameter Readout lever(outputName="throttle", label="Throttle", factor=100, displayUnit="%");
  parameter Readout power(outputName="exhaustPower", label="Power", factor=100, displayUnit="%");
  parameter Readout steer(outputName="noseWheelAngle", label="Steer", factor=57.295779513, displayUnit="deg");
  parameter Readout flaps(outputName="flapExtension", label="Trailing flaps", factor=20, displayUnit="deg");
  parameter Readout lef(outputName="leadingEdgeAngle", label="Leading edge", factor=57.295779513, displayUnit="deg");
  parameter Readout undercarriage(outputName="landingGearExtension", label="Gear", factor=100, displayUnit="%");
  parameter OptionalReadout gearMotion(outputName="gearMotion", label="");
  parameter OptionalReadout gearLocked(outputName="gearLocked", label="");
  parameter Readout crash(outputName="crashTime", label="", respawnDelay=3);
  parameter Readout masterSwitch(outputName="exteriorLightCommand", label="");
  parameter Readout positionSwitch(outputName="positionLightCommand", label="");
  parameter Readout strobeSwitch(outputName="strobeCommand", label="");
  parameter Readout recognitionSwitch(outputName="recognitionCommand", label="");
  parameter Readout waterImpact(outputName="ditchTime", label="");
  parameter Readout jetIntensity(outputName="jetIntensity", label="");
  parameter Readout afterburner(outputName="afterburner", label="");
  parameter Readout nozzleOpening(outputName="nozzleOpening", label="");
  parameter Readout wingVapor(outputName="wingVapor", label="");
  parameter Readout transonicVapor(outputName="transonicVapor", label="");
  parameter Readout shockSlope(outputName="shockSlope", label="");
  parameter Readout navigationLight(outputName="navigationLight", label="");
  parameter Readout recognitionLight(outputName="recognitionLight", label="");
  parameter Readout strobeLight(outputName="strobeLight", label="");
  parameter Readout landingLight(outputName="landingLight", label="");
  parameter Readout taxiLight(outputName="taxiLight", label="");
  parameter OptionalReadout speedBrakePosition(outputName="speedBrakeAngle", label="");
  parameter OptionalReadout wheelForce(outputName="wheelLoad", label="");
  parameter OptionalReadout mainWheelForce(outputName="mainWheelLoad", label="");
  parameter OptionalReadout groundSpeed(outputName="groundSpeed", label="");
  parameter OptionalReadout touchdown(outputName="touchdownSpeed", label="Touchdown", factor=1.94384449244, displayUnit="kt GS", hideWhenZero=true);
  parameter OptionalReadout groundRoll(outputName="landingRoll", label="Roll", factor=3.280839895, displayUnit="ft", hideWhenZero=true);
  parameter OptionalReadout canopyPosition(outputName="canopyOpening", label="");
  parameter OptionalReadout wheelBrakeInput(outputName="brakeCommand", label="");
  parameter OptionalReadout trimPitch(outputName="elevatorTrim", label="");
  parameter OptionalReadout trimRoll(outputName="aileronTrim", label="");
  parameter OptionalReadout trimYaw(outputName="rudderTrim", label="");
  parameter Readout heightAboveAirport(outputName="heightAboveAirport", label="");
  parameter Readout mach(outputName="mach", label="");
  parameter Readout hudHeading(outputName="hudHeading", label="");
  parameter Readout hudBank(outputName="hudBank", label="");
  parameter Readout hudPitch(outputName="hudPitch", label="");
  parameter Readout hudHorizon(outputName="hudHorizon", label="");
  parameter Readout hudLadderSpacing(outputName="hudLadderSpacing", label="");
  parameter Readout hudFlightPathX(outputName="hudFlightPathX", label="");
  parameter Readout hudFlightPathY(outputName="hudFlightPathY", label="");
  parameter OptionalReadout launchParked(outputName="launchParked", label="", fallback=1);
  parameter OptionalReadout localizerVisible(outputName="localizerVisible", label="");
  parameter OptionalReadout glideSlopeVisible(outputName="glideSlopeVisible", label="");
  parameter OptionalReadout localizer(outputName="localizer", label="");
  parameter OptionalReadout glideSlope(outputName="glideSlope", label="");
  parameter OptionalReadout runwayDistance(outputName="runwayDistance", label="", fallback=-1);
  parameter OptionalReadout towerCall(outputName="towerCall", label="");
  parameter OptionalReadout towerTransmission(outputName="towerTransmission", label="");

  parameter OptionalReadout mass(outputName="grossMass", label="");
  parameter OptionalReadout endurance(outputName="endurance", label="Est", factor=0.01666666667, displayUnit="min", precision=1, hideWhenZero=true);
  parameter OptionalReadout fuel(outputName="fuelRemaining", label="Fuel", factor=2.20462262, displayUnit="lb");
  parameter OptionalReadout burn(outputName="fuelFlow", label="Flow", factor=7936.64144, displayUnit="lb/h");
  parameter OptionalReadout engaged(outputName="autopilotEngaged", label="");
  parameter OptionalReadout headingActive(outputName="headingHoldActive", label="HDG HOLD", annunciator=true);
  parameter OptionalReadout altitudeActive(outputName="altitudeHoldActive", label="ALT HOLD", annunciator=true);
  parameter OptionalReadout lowFuelCue(outputName="lowFuelAlert", label="LOW FUEL", annunciator=true);
  parameter OptionalReadout holdOffCue(outputName="holdOffAlert", label="AP OFF", annunciator=true);
  parameter OptionalReadout altitudeCue(outputName="altitudeAlert", label="ALTITUDE", annunciator=true);
  parameter OptionalReadout airSpeedCue(outputName="airSpeedAlert", label="AIRSPEED", annunciator=true);
  parameter OptionalReadout calibrated(outputName="calibratedAirspeed", label="");
  parameter OptionalReadout overSpeedCue(outputName="overSpeedAlert", label="");
  parameter OptionalReadout airframeSpeedCue(outputName="airframeSpeedAlert", label="AIRFRAME > 800 KCAS", annunciator=true);
  parameter OptionalReadout gearSpeedCue(outputName="gearSpeedAlert", label="GEAR > 300 KCAS", annunciator=true);
  parameter OptionalReadout machSpeedCue(outputName="machSpeedAlert", label="MACH > 2.05", annunciator=true);
  parameter OptionalReadout engineOutCue(outputName="engineOutAlert", label="ENGINE OUT", annunciator=true);
  parameter OptionalReadout gearCue(outputName="gearAlert", label="CHECK GEAR", annunciator=true);
  parameter OptionalReadout terrainCue(outputName="terrainAlert", label="TERRAIN", annunciator=true);
  parameter OptionalReadout stallCue(outputName="stallAlert", label="STALL", annunciator=true);
  parameter OptionalReadout pullUpCue(outputName="pullUpAlert", label="PULL UP", annunciator=true);

  parameter Rumoca.Audio.Emitter starter(clip="audio/engine-start.opus", drive="jetIntensity", mode="rising", muteAfter="crashTime",
    cabinRadius=3, cabinOpen="canopyOpening", cabinGain=0.77, cabinCutoff=3550,
    propagate=true, referenceDistance=135, maxDistance=4200, curve=[0, 1, 0.53]);
  parameter Rumoca.Audio.Emitter turbine(clip="audio/engine-idle.opus", drive="exhaustPower", gate="jetIntensity", muteAfter="crashTime",
    cabinRadius=3, cabinOpen="canopyOpening", cabinGain=0.87, cabinCutoff=3400, attack=14.5,
    propagate=true, referenceDistance=100, maxDistance=4800,
    curve=[0, 1, 0.245; 0.08, 1.08, 0.27; 0.24, 1.28, 0.19; 0.5, 1.48, 0.05; 1, 1.5, 0.025]);
  parameter Rumoca.Audio.Emitter exhaust(clip="audio/engine-dry.opus", drive="exhaustPower", gate="jetIntensity", muteAfter="crashTime",
    cabinRadius=3, cabinOpen="canopyOpening", cabinGain=0.34, cabinCutoff=1320,
    propagate=true, referenceDistance=230, maxDistance=15000,
    curve=[0, 0.66, 0.018; 0.14, 0.78, 0.16; 0.35, 0.91, 0.45; 0.5, 1, 0.68; 1, 1.015, 0.26]);
  parameter Rumoca.Audio.Emitter burner(clip="audio/engine-burner.opus", drive="afterburner", gate="jetIntensity", muteAfter="crashTime",
    cabinRadius=3, cabinOpen="canopyOpening", cabinGain=0.3, cabinCutoff=1060,
    propagate=true, referenceDistance=350, maxDistance=23000,
    curve=[0, 0.93, 0; 0.16, 0.965, 0.22; 0.6, 0.985, 0.56; 1, 1, 0.91]);
  parameter Rumoca.Audio.Emitter rumble(clip="audio/engine-burner.opus", drive="jetIntensity", bandpass=95, muteAfter="crashTime",
    cabinRadius=3, cabinOpen="canopyOpening", cabinGain=0.59, cabinCutoff=0,
    propagate=true, referenceDistance=72, maxDistance=10500,
    curve=[0, 0.52, 0; 0.1, 0.58, 0.045; 0.45, 0.64, 0.41; 1, 0.7, 0.92]);
  parameter Rumoca.Audio.Emitter windNoise(clip="modelica://RumPakStd/Resources/Audio/Effects/airspeed.opus", drive="airspeed", muteAfter="crashTime",
    referenceDistance=35, maxDistance=170,
    curve=[0, 0.65, 0; 35, 0.75, 0.06; 120, 1, 0.22; 230, 1.2, 0.39; 420, 1.5, 0.63]);
  parameter Rumoca.Audio.Emitter pump(clip="modelica://RumPakStd/Resources/Audio/Effects/gear-pump.opus", drive="gearMotion",
    muteAfter="crashTime", referenceDistance=13, maxDistance=90, curve=[0, 0.65, 0; 0.2, 0.74, 0.09; 1, 1, 0.31]);
  parameter Rumoca.Audio.Emitter lock(clip="modelica://RumPakStd/Resources/Audio/Effects/gear-lock.opus", drive="gearLocked",
    mode="rising", muteAfter="crashTime", referenceDistance=15, maxDistance=100, curve=[0, 1, 0.73]);
  parameter Rumoca.Audio.Emitter impact(clip="modelica://RumPakStd/Resources/Audio/Effects/impact.opus", drive="crashTime", mode="once",
    muteAfter="ditchTime", referenceDistance=75, maxDistance=950, curve=[0, 1, 0.94]);
  parameter Rumoca.Audio.Emitter voiceCheck(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-flight-control.opus",
    drive="jetIntensity", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter lowFuelCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-low-fuel.opus",
    drive="lowFuelAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter holdOffCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-autopilot-off.opus",
    drive="holdOffAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter altitudeCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-altitude.opus",
    drive="altitudeAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter airSpeedCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-airspeed.opus",
    drive="airSpeedAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter overSpeedCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-over-speed.opus",
    drive="overSpeedAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter engineOutCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-caution.opus",
    drive="engineOutAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter gearCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-gear.opus",
    drive="gearAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter terrainCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-terrain.opus",
    drive="terrainAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter stallCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-stall.opus",
    drive="stallAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.Audio.Emitter pullUpCall(clip="modelica://RumPakStd/Resources/Audio/Effects/alert-pull-up.opus",
    drive="pullUpAlert", mode="rising", voice=true, muteAfter="crashTime", curve=[0, 1, 0.8]);
  parameter Rumoca.GUI.Tachometer turbineShaft(outputName="turbineAngle", label="Turbine", link=27, repeats=32);
  parameter Rumoca.GUI.Tachometer fanShaft(outputName="fanAngle", label="Fan", link=28, repeats=20);
end Controls;
