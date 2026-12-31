within RumPakStd;
package GUI "Standard world instruments and entity controls"
  model CatalogLinks "Saved placement identities retained across standard pack releases"
    output String defaultWorld="ocean", noEntity="none", heldVessel="vessel", defaultSite="default";
    output String catalogPrefix="RumPakStd." "Prefix elided in standard pack catalog IDs";
    output String scenarioNames[2]={"RumocaLabScenario","RumocaSimScenario"}
      "Write the current wrapper and also accept its former name on import";
    output String entityKeys[1,2]={{"Actor","actor"}};
    output String formerEntityRoot="Plant" "Default class name used by old entity links";
    output String formerModels[2,2]={
      {"RumPakStd.Entities.Rdd2.System","RumPakStd.Entities.Rdd2.Standalone"},
      {"RumPakStd.Worlds.Indianapolis.World","RumPakCities.Worlds.Indianapolis.World"}};
  end CatalogLinks;

  model SessionControls "Session layout and flight-stick bindings for the ocean controls"
    extends Rumoca.GUI.Default;
    parameter String stickAxes[:,3]={{"throttle","KeyW","KeyS"},{"yaw","KeyA","KeyD"},
      {"pitch","ArrowUp","ArrowDown"},{"roll","ArrowRight","ArrowLeft"}};
    parameter String directButtons[:]={"AimUp","AimDown","VestInflate","VestVent","StrafeLeft","StrafeRight"};
    parameter String layouts[:,4]={
      {"","movement","transmitter","normal"},
      {"boat","surface","transmitter","normal"},{"motorboat","surface","transmitter","normal"},
      {"whale","swim","transmitter","normal"},{"manta","swim","transmitter","normal"},
      {"gull","flight","transmitter","reverse"},{"shark","flight","transmitter","reverse"},
      {"diver","diving","divingRc","normal"},{"learnedDiver","training","training","normal"},
      {"sub","survey","survey","normal"}} "Input profile, WASD bindings, mode 2 bindings and pitch sense";
    parameter String transmitter[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"ArrowUp","ArrowUp"},{"ArrowDown","ArrowDown"},{"ArrowLeft","ArrowLeft"},{"ArrowRight","ArrowRight"}};
    parameter String movement[:,2]={{"KeyW","ArrowUp"},{"KeyS","ArrowDown"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","KeyW"},{"KeyF","KeyS"}};
    parameter String surface[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"}};
    parameter String swim[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","ArrowUp"},{"KeyF","ArrowDown"}};
    parameter String flight[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","ArrowDown"},{"KeyF","ArrowUp"}};
    parameter String diving[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","ArrowUp"},{"KeyF","ArrowDown"},
      {"ArrowUp","VestInflate"},{"ArrowDown","VestVent"}};
    parameter String divingRc[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"ArrowLeft","ArrowLeft"},{"ArrowRight","ArrowRight"},{"KeyR","ArrowUp"},{"KeyF","ArrowDown"},
      {"ArrowUp","VestInflate"},{"ArrowDown","VestVent"}};
    parameter String survey[:,2]={{"KeyW","ArrowUp"},{"KeyS","ArrowDown"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","KeyW"},{"KeyF","KeyS"},
      {"ArrowLeft","KeyA"},{"ArrowRight","KeyD"},{"ArrowUp","AimUp"},{"ArrowDown","AimDown"}};
    parameter String training[:,2]={{"KeyW","KeyW"},{"KeyS","KeyS"},{"KeyA","KeyA"},{"KeyD","KeyD"},
      {"KeyQ","ArrowLeft"},{"KeyE","ArrowRight"},{"KeyR","ArrowUp"},{"KeyF","ArrowDown"},
      {"ArrowUp","KeyW"},{"ArrowDown","KeyS"},{"ArrowLeft","KeyA"},{"ArrowRight","KeyD"},
      {"KeyZ","StrafeLeft"},{"KeyC","StrafeRight"},{"Equal","VestInflate"},{"Minus","VestVent"},
      {"PageUp","VestInflate"},{"PageDown","VestVent"}};
  end SessionControls;

  model ShaftLever "Direct pressure or maintained slider position on a powered launch or tender"
    input Real forwardKey,reverseKey,forwardAxis,reverseAxis,fast,fine;
    input Real enabled,leverHeld,leverPercent;
    input Real retained,position,elapsed "A maintained lever slews one unit per second";
    output Real command,percent;
  protected
    Real magnitude,request;
  equation
    magnitude=noEvent(if fine>0 then .25 else if fast>0 then 1 else .72);
    request=noEvent(if retained>0 then position+(forwardKey-reverseKey)*elapsed
      elseif leverHeld>0 then leverPercent/100 else
      magnitude*((forwardKey+forwardAxis)-(reverseKey+reverseAxis)));
    command=noEvent(if enabled>0 then max(-1,min(1,request)) else 0);
    percent=noEvent(floor(100*command+.5));
  end ShaftLever;

  model BoatHelm "A tender yields the helm to the launched craft. The cruiser retains its wheel"
    input Real throttle,yaw,wheel,away,tender,auxiliary;
    output Real atHelm,steering,speed,turn;
  equation
    atHelm=noEvent(if away>0 or (tender>0 and auxiliary>0) then 0 else 1);
    steering=noEvent(if atHelm<=0 then 0 elseif abs(yaw)>0 then yaw else wheel);
    speed=throttle*noEvent(if throttle>=0 then 5 else 2);
    turn=.25*steering;
  end BoatHelm;

  model OceanLegend "Shared instrument labels and operator prompts in the Ocean preview"
    output String engineUnit="rpm",speedUnit="kn",starting="Starting engine…";
    output Integer speedPrecision=1;
    output String walkKeys="W/S walk · A/D turn · V camera",resetKey="KeyR",resetHint="R respawn";
    output String walkingSource="AgiBot SONIC",fallen="AgiBot fell · Use Respawn to recover";
  end OceanLegend;

  model BoatReadout "Signed through-water speed and the starting display of the engine tachometer"
    input Real rpm,speed,starter;
    output Real revolutions,knots,starting;
  equation
    revolutions=noEvent(floor(rpm+.5));
    knots=(3600/1852)*speed;
    starting=noEvent(if starter>1e-6 then 1 else 0);
  end BoatReadout;

  model OceanWindow "Keep the unserved fractional step. An online crew discards expired whole steps"
    input Real pending,accepted,step,limit,online;
    output Real remainder,expired,expiredMs;
  protected
    Real left;
  equation
    left=max(0,pending-.01*accepted);
    expired=noEvent(if online>0 then max(0,floor((left-limit+1e-9)/step)) else 0);
    expiredMs=expired*step*1000;
    remainder=max(0,left-expired*step);
  end OceanWindow;

  model OceanFrame "Admission to the 100 Hz Ocean clock for a worker or a split surface solver"
    input Real now,prior,ready,running,hidden;
    input Real pending,rate,online,sailing,split,preview,catchUp;
    output Real active,elapsed,step,budget,ticks,expired,expiredMs;
  protected
    Real wall,requested,ceiling;
    OceanWindow window(pending=requested,accepted=0,step=step,limit=.05,online=online);
  equation
    active=noEvent(if ready>0 and running>0 and hidden<=0 then 1 else 0);
    wall=max(0,(now-prior)/1000);
    elapsed=noEvent(if preview>0 then min(.075,wall) elseif split>0 and online<=0 then min(.25,wall) else wall);
    step=noEvent(if sailing>0 and split<=0 then .02 else .01);
    ceiling=noEvent(if preview>0 or split>0 then .1 else catchUp);
    requested=active*noEvent(if online>0 then pending+elapsed else min(ceiling*rate,pending+elapsed*rate));
    budget=window.remainder;
    ticks=noEvent(floor(budget/.01));
    expired=window.expired;
    expiredMs=window.expiredMs;
  end OceanFrame;

  model WalkingPoll "Wait for a visible walk and retry failures only after the first pose"
    input Real paused,hidden,failed,started,elapsedMs;
    output Real suspended,retry,delayMs;
  equation
    suspended=noEvent(if paused>0 or hidden>0 then 1 else 0);
    retry=noEvent(if failed>0 and started<=0 then 0 else 1);
    delayMs=max(0,noEvent(if suspended>0 then 250 elseif failed>0 then 1000 else 20)-elapsedMs);
  end WalkingPoll;

  model PilotMotion "Map the two transmitter sticks to forward-left-up commands in manual flight"
    input Real enabled, gain, pitch, roll, throttle, yaw;
    output Real forward, left, climb, turn;
  equation
    forward=noEvent(if enabled>0 then gain*pitch else 0);
    left=noEvent(if enabled>0 then -gain*roll else 0);
    climb=noEvent(if enabled>0 then throttle else 0);
    turn=noEvent(if enabled>0 then yaw else 0);
  end PilotMotion;

  record OceanMap "Geographic coordinates and Sentinel-2 chart imagery"
    parameter String timeZoneLabel="World local time (Eastern)";
    parameter Integer precision=4;
    parameter Integer markerPrecision=2;
    parameter String northLabel="° N",southLabel="° S",eastLabel="° E",westLabel="° W";
    parameter String coordinateSeparator=" ",markerSeparator=", ",nameSeparator=" · ";
    parameter Integer minZoom=3;
    parameter Integer maxZoom=14;
    parameter String attribution="Sentinel-2 cloudless 2016 by EOX IT Services GmbH (contains modified Copernicus Sentinel data 2016), CC BY 4.0, https://s2maps.eu";
  end OceanMap;

  record FishFinder "Forward sonar in the body frame of a swimming animal"
    parameter String bearing="Bearing",elevation="Elevation",unitLabel=" m";
    parameter String background="#081d26",grid="#37606a",echo="#ffcd70",ink="#a4d4d7";
    parameter String font="11px monospace";
  end FishFinder;

  model Charts "Navigation charts and instrument presets for the standard worlds"
    import Rumoca.GUI.ChartLayer;
    import Survey = RumPakStd.Worlds.PurdueAirport.Layout;
    parameter Rumoca.GUI.MapStyle style;
    parameter OceanMap imagery;
    parameter FishFinder finder;
    parameter Rumoca.GUI.RadioPreset islandRadio(stationWorld="RumPakStd.Worlds.Ocean.World",genre="Tropical");
    parameter ChartLayer ocean(span=350, bathymetry=true, world="RumPakStd.Worlds.Ocean.World", west=-250, south=-250, east=250, north=250);
    parameter ChartLayer airport(span=2500, file="chart.jpg", world="RumPakStd.Worlds.PurdueAirport.World", west=-11900, south=-9950, east=12100, north=10050);
    parameter Rumoca.GUI.ChartBackdrop lafayette(behind=airport.world, file="lafayette.jpg",
      west=-72000, south=-72000, east=72000, north=72000);
    parameter Rumoca.GUI.ChartBackdrop midwest(behind=airport.world, file="midwest.png",
      west=-320000, south=-320000, east=320000, north=320000);
    parameter Rumoca.GUI.ChartLandmark klaf(layer=airport.world, label="KLAF");
    parameter Rumoca.GUI.ChartRunway mainRunway(
      onChart=airport.world, firstEnd="10", farEnd="28",
      pavement=Survey.runways[1,:], inset=Survey.thresholdDisplacement[1,:],
      edges="HIRL", firstApproach="MALSR", farApproach="REIL");
    parameter Rumoca.GUI.ChartRunway crossingRunway(
      onChart=airport.world, firstEnd="05", farEnd="23",
      pavement=Survey.runways[2,:], inset=Survey.thresholdDisplacement[2,:],
      edges="MIRL", firstApproach="REIL", farApproach="REIL");
    parameter ChartLayer city(span=80, world="RumPakStd.Worlds.City.World", west=-72, south=-48, east=72, north=48);
    parameter ChartLayer farm(span=360, world="RumPakStd.Worlds.Farm.World", west=-640, south=-520, east=520, north=640);
    parameter ChartLayer park(span=380, world="RumPakStd.Worlds.McAllisterPark.World", west=-640, south=-520, east=520, north=640);
    parameter ChartLayer basin(span=45, world="RumPakStd.Worlds.IihrWaveBasin.Basin", west=-8, south=-14, east=40, north=14);
    parameter ChartLayer tunnel(span=24, world="RumPakStd.Worlds.AucklandTwistedWindTunnel.TestSection", west=-12, south=-8, east=12, north=8);
  end Charts;

  partial model HullAudio "Waterline and wind observations shared by sailing and powered craft"
    parameter Rumoca.Audio.Emitter lapWater(
      clip="modelica://RumPakStd/Resources/Audio/Effects/hull-lapping.opus",drive="speed",
      referenceDistance=16,maxDistance=230,
      curve=[0,0.94,0.82;0.65,1,0.72;2.2,1.12,0.20;4,1.16,0]);
    parameter Rumoca.Audio.Emitter hullBubbles(
      clip="modelica://RumPakStd/Resources/Audio/Effects/hull-wash.opus",drive="speed",
      referenceDistance=19,maxDistance=320,
      curve=[0,0.70,0;0.7,0.78,0.09;1.55,0.90,0.34;3.1,1.1,0.70;5.1,1.14,0.74;6.7,1.18,0.13]);
    parameter Rumoca.Audio.Emitter bowSpray(
      clip="modelica://RumPakStd/Resources/Audio/Effects/hull-rush.opus",drive="speed",
      referenceDistance=21,maxDistance=370,
      curve=[0,0.9,0;3.1,0.93,0;5.1,1,0.19;6.7,1.08,0.78;12,1.25,0.98]);
    parameter Rumoca.Audio.Emitter rigWind(
      clip="modelica://RumPakStd/Resources/Audio/Effects/mild-wind.opus",drive="apparent",
      referenceDistance=23,maxDistance=240,
      curve=[0,0.6,0;2,0.75,0.065;6,1,0.21;11,1.15,0.42;22,1.4,0.74]);
  end HullAudio;

  partial model Sailing "Manual helm, sail controls and instruments common to both rigs"
    import Rumoca.GUI.Control;
    import Rumoca.GUI.Readout;
    extends HullAudio;
    parameter Rumoca.GUI.DisplacementWake wake(sourceField="system.bowSources",
      headingField="system.heading",forwardField="system.surge",lateralField="system.sway");
    parameter Rumoca.GUI.Page helmPage(bankName="Helm",heading="Helm",detail="Steer and adjust the mainsheet");
    parameter Rumoca.GUI.Page sailPage(bankName="Sail trim",heading="Sail trim",detail="Running rigging and sail aerodynamics");
    parameter Rumoca.GUI.Page coursePage(bankName="Regatta",heading="Regatta",detail="Start sequence, marks and penalties");
    parameter Rumoca.GUI.Page fleetPage(bankName="Fleet",section="players",heading="Race fleet",detail="Add or remove computer-controlled boats");
    parameter Control rudder(id="helm",label="Rudder",lowLabel="Starboard",highLabel="Port",bank="Helm",gesture="axis",
      key="KeyA",negativeKey="KeyD",positiveLeft=true,alternate="PadLeftLeft",negativeAlternate="PadLeftRight",inhibitedBy="autopilot");
    parameter Control winch(id="winch",label="Mainsheet",lowLabel="Haul in",highLabel="Ease",bank="Helm",gesture="axis",
      key="KeyW",negativeKey="KeyS",inhibitedBy="autopilot");
    parameter Control pilot(id="autopilot",label="Autopilot",activeLabel="Auto helm",key="KeyP",bank="Helm");
    parameter Rumoca.GUI.Selector sailAero(id="sailVortexLattice",label="Sail aerodynamics",bank="Sail trim",
      key="Digit7",optional=true,options={"Panel model","Steady vortex lattice","Unsteady vortex lattice (experimental)"});
    parameter Rumoca.GUI.Indicator aeroState(outputName="activeSailAerodynamics",label="Active model",
      bank="Sail trim",showWith="sailVortexLattice",states={"Panel","Steady lattice","Unsteady lattice"});
    parameter Readout logSpeed(outputName="speed",label="Speed",factor=1.94384449244,displayUnit="kt",precision=1);
    parameter Readout course(outputName="course",label="Heading",displayUnit="°");
    parameter Readout heel(outputName="heel",label="Heel",factor=57.295779513,displayUnit="°",precision=1);
    parameter Readout anemometer(outputName="apparent",label="Apparent wind",factor=1.94384449244,displayUnit="kt",precision=1,bank="Helm");
    parameter Readout vane(outputName="angle",label="Wind angle",factor=57.295779513,displayUnit="°",bank="Helm");
    parameter Readout rudderAngle(outputName="rudder",label="Rudder",factor=57.295779513,displayUnit="°",bank="Helm");
    parameter Readout mainsheet(outputName="payout",label="Sheet out",factor=100,displayUnit="cm",precision=1,bank="Helm");
    parameter Readout hit(outputName="contact",label="Contact",displayUnit="N",hideWhenZero=true);
    parameter Rumoca.GUI.Instances marks(renderPath="race.render",
      modelKey="Entities.Buoy",asset="Buoy.glb",count=3,showWith="startSignal");
    parameter Rumoca.GUI.Instances entrants(renderPath="fleet.render",
      modelKey="Entities.Hobie16.Plant",asset="hobie-rigged.glb",count=2,showWith="fleetSize");
    parameter Rumoca.GUI.Indicator amber(outputName="amberStage",label="A · Amber",bank="Fleet",showWith="fleetSize",
      hideWhenZero=true,states={"Off","Pre-start","Start line","1 · Port","2 · Port","Finish line","Finished"});
    parameter Rumoca.GUI.OptionalReadout amberClock(outputName="amberTime",label="Elapsed A",bank="Fleet",
      showWith="fleetSize",timer=true,precision=1,hideWhenZero=true);
    parameter Rumoca.GUI.Indicator blue(outputName="blueStage",label="B · Blue",bank="Fleet",showWith="fleetSize",
      hideWhenZero=true,states={"Off","Pre-start","Start line","1 · Port","2 · Port","Finish line","Finished"});
    parameter Rumoca.GUI.OptionalReadout blueClock(outputName="blueTime",label="Elapsed B",bank="Fleet",
      showWith="fleetSize",timer=true,precision=1,hideWhenZero=true);
    parameter Rumoca.GUI.ChartCommand layoutRequest(chartRequest="laySignal",chartTarget="layTarget",chartEast="layEast",chartNorth="layNorth",
      chartStatus="layoutStatus",chartHint="Choose a spot on the chart");
    parameter Rumoca.GUI.ChartPoint amberHull(pointKey="amber",label="A",labelOffsetX=-24,labelOffsetY=-20,showWith="fleetSize",visibleWhen="amberStage",
      eastSignal="fleet.vessels[1,2]",northSignal="fleet.vessels[1,3]",color=16751441);
    parameter Rumoca.GUI.ChartPoint blueHull(pointKey="blue",label="B",labelOffsetX=24,labelOffsetY=20,showWith="fleetSize",visibleWhen="blueStage",
      eastSignal="fleet.vessels[2,2]",northSignal="fleet.vessels[2,3]",color=7724031);
    parameter Rumoca.GUI.ChartPoint center(pointKey="center",showWith="startSignal",
      eastSignal="race.gateCenter[1]",northSignal="race.gateCenter[2]",fromPoint="lee",color=16761898);
    parameter Rumoca.GUI.ChartPoint windward(pointKey="windward",tool=2,toolLabel="Set 1",showWith="startSignal",label="1",
      eastSignal="race.markEast[1]",northSignal="race.markNorth[1]",fromPoint="center",color=16761898);
    parameter Rumoca.GUI.ChartPoint lee(pointKey="lee",tool=3,toolLabel="Set 2",showWith="startSignal",label="2",
      eastSignal="race.markEast[2]",northSignal="race.markNorth[2]",fromPoint="windward",color=16761898);
    parameter Rumoca.GUI.ChartPoint pin(pointKey="pin",tool=1,toolLabel="Set pin",showWith="startSignal",label="P",labelOffsetX=-20,labelOffsetY=14,
      eastSignal="race.startGateEnds[1,1]",northSignal="race.startGateEnds[1,2]",color=9895152);
    parameter Rumoca.GUI.ChartPoint committee(pointKey="committee",showWith="startSignal",
      eastSignal="race.startGateEnds[2,1]",northSignal="race.startGateEnds[2,2]",fromPoint="pin",color=9895152);
    parameter Rumoca.GUI.ChartPoint aim(pointKey="aim",showWith="startSignal",label="◆",
      eastSignal="race.pilotTarget[1]",northSignal="race.pilotTarget[2]",fromPoint="subject",color=16777215);
    parameter Rumoca.GUI.Selector sequence(id="startSequence",label="Countdown",optional=true,
      bank="Regatta",key="Digit5",neutral=1,options={"Now","1 minute","5 minutes"});
    parameter Control signal(id="startSignal",label="Call a start",bank="Regatta",gesture="count",key="KeyY",optional=true);
    parameter Rumoca.GUI.Selector competitors(id="fleetSize",label="NPC opponents",optional=true,
      bank="Fleet",key="Digit6",options={"Solo","1 Hobie","2 Hobies"});
    parameter Rumoca.GUI.Indicator stage(outputName="raceStage",summary=true,label="Course",bank="Regatta",showWith="startSignal",
      states={"Pre-start","Start line","1 · Port","2 · Port","Finish line","Finished"});
    parameter Rumoca.GUI.Indicator recall(outputName="raceRecall",summary=true,label="Line",bank="Regatta",showWith="startSignal",
      hideWhenZero=true,states={"Clear","Return to start"});
    parameter Rumoca.GUI.Indicator courseEdit(outputName="layoutStatus",label="Course edit",bank="Fleet",showWith="startSignal",
      states={"Map ready","New course","Too shallow","Too close","Out of bounds","Sailing now"});
    parameter Rumoca.GUI.OptionalReadout owed(outputName="penaltyTurns",summary=true,label="Turns owed",bank="Regatta",
      showWith="startSignal",hideWhenZero=true);
    parameter Rumoca.GUI.OptionalReadout turnProgress(outputName="turnProgress",label="Turn",bank="Regatta",
      showWith="startSignal",displayUnit="°",hideWhenZero=true);
    parameter Rumoca.GUI.OptionalReadout countdown(outputName="raceCountdown",summary=true,label="To signal",bank="Regatta",
      showWith="startSignal",timer=true,hideWhenZero=true);
    parameter Rumoca.GUI.OptionalReadout run(outputName="raceElapsed",label="Race time",bank="Regatta",
      showWith="startSignal",timer=true);
    parameter Rumoca.GUI.OptionalReadout bearing(outputName="raceBearing",label="Steer",bank="Regatta",
      showWith="startSignal",displayUnit="°");
    parameter Rumoca.GUI.OptionalReadout distance(outputName="raceDistance",label="To target",bank="Regatta",
      showWith="startSignal",displayUnit="m",precision=1);
    parameter Rumoca.GUI.OptionalReadout lap(outputName="raceLap",label="Lap",bank="Fleet",
      showWith="startSignal",timer=true,precision=1);
    parameter Rumoca.GUI.OptionalReadout best(outputName="bestLap",label="Best lap",bank="Fleet",
      showWith="startSignal",timer=true,precision=1,hideWhenZero=true);
  end Sailing;

  partial model SubmergedAudio "Water passing a moving hull, diver or animal"
    parameter Rumoca.Audio.Emitter waterFlow(clip="modelica://RumPakStd/Resources/Audio/Effects/swim-flow.opus",
      drive="speed",referenceDistance=3,maxDistance=24,
      curve=[0,.47,0;.25,.52,.055;1,.66,.16;3,.85,.28;8,1.12,.47]);
  end SubmergedAudio;

  model Walking "Signed walking commands and committed contact telemetry"
    import Rumoca.GUI.Control;
    import Rumoca.GUI.Readout;
    parameter Control walk(id="stride",bank="Walking",label="Stride",gesture="axis",
      lowLabel="Back",highLabel="Forward",key="KeyW",negativeKey="KeyS",
      alternate="PadLeftUp",negativeAlternate="PadLeftDown");
    parameter Control steer(id="turn",bank="Walking",label="Turn",gesture="axis",positiveLeft=true,
      lowLabel="Right",highLabel="Left",key="KeyA",negativeKey="KeyD",
      alternate="PadLeftLeft",negativeAlternate="PadLeftRight");
    parameter Control fast(id="brisk",bank="Walking",label="Walk faster",gesture="hold",key="ShiftLeft",alternate="PadA");
    parameter Readout motion(outputName="speed",label="Speed",displayUnit="m/s",precision=2);
    parameter Readout traveled(outputName="distance",label="Distance",displayUnit="m",precision=1);
    parameter Readout footfalls(outputName="steps",label="Steps");
    parameter Readout stopped(outputName="blocked",label="Obstacle",annunciator=true,hideWhenZero=true);
  end Walking;

  model Swimming "Common underwater steering and telemetry"
    import Rumoca.GUI.Control;
    import Rumoca.GUI.Readout;
    extends SubmergedAudio;
    parameter Control steer(id="turn",bank="Swim",label="Turn",gesture="axis",key="KeyA",negativeKey="KeyD",positiveLeft=true,inhibitedBy="patrol");
    parameter Control effort(id="effort",bank="Swim",label="Stroke effort",gesture="axis",key="KeyW",negativeKey="KeyS",inhibitedBy="patrol");
    parameter Control pitch(id="pitch",bank="Swim",label="Ascend or dive",gesture="axis",key="ArrowUp",negativeKey="ArrowDown",inhibitedBy="patrol");
    parameter Control roll(id="bank",bank="Swim",label="Roll",gesture="axis",key="ArrowRight",negativeKey="ArrowLeft",inhibitedBy="patrol");
    parameter Control sprint(id="sprint",bank="Swim",label="Sprint",gesture="hold",key="ShiftLeft",alternate="ShiftRight",inhibitedBy="patrol");
    parameter Control autoSwim(id="patrol",bank="Swim",label="Auto swim",activeLabel="Auto swim",key="KeyP");
    parameter Readout depth(outputName="depth",label="Depth",displayUnit="m",precision=1);
    parameter Readout speed(outputName="speed",label="Speed",displayUnit="m/s",precision=1);
    parameter Readout climb(outputName="climbRate",label="Vertical speed",displayUnit="m/s",precision=2,bank="Swim");
    parameter Readout bottom(outputName="heightAboveTerrain",label="Bed clearance",displayUnit="m",precision=1,bank="Swim");
    parameter Readout watts(outputName="power",label="Effort",displayUnit="W",bank="Swim");
  end Swimming;

  model DisplacingSwimmer "Swimming with a surface wake driven by the body sections"
    extends Swimming;
    parameter Rumoca.GUI.DisplacementWake wake(sourceField="system.bowSources",
      headingField="system.wakeHeading",forwardField="system.wakeForward",
      lateralField="system.wakeLateral",singleBow=true);
  end DisplacingSwimmer;

  model Powerboat "Shared single-lever helm"
    import Rumoca.GUI.Control;
    import Rumoca.GUI.Readout;
    extends HullAudio;
    parameter Rumoca.GUI.DisplacementWake wake(sourceField="system.bowSources",
      headingField="system.wakeHeading",forwardField="system.wakeForward",lateralField="system.wakeLateral",singleBow=true);
    parameter Rumoca.GUI.Paths windVector(pointArray="system.flowArrows",layout="vectors",layer="airFlow",
      caption="Apparent wind",readings="system.flowSpeed",displayUnit="m/s",color=10193407);
    parameter Rumoca.GUI.Paths currentVector(pointArray="system.flowArrows",layout="vectors",first=2,layer="currentFlow",
      caption="Water velocity",readings="system.flowSpeed",displayUnit="m/s",color=7390183);
    parameter Rumoca.Audio.Emitter ignition(clip="modelica://RumPakStd/Resources/Audio/Effects/inboard-starter.opus",
      drive="starterRemaining",mode="rising",referenceDistance=15,maxDistance=82,
      curve=[0,1,0.92;1,1,0.92]);
    parameter Rumoca.Audio.Emitter engineNote(clip="modelica://RumPakStd/Resources/Audio/Effects/inboard-loop.opus",
      drive="rpm",gate="engineRunning",attack=.045,referenceDistance=17,maxDistance=160,
      curve=[0,.65,.28;650,.77,.43;1400,.99,.57;2300,1.27,.74;2900,1.55,.90;5900,2.08,.92]);
    parameter Rumoca.Audio.Emitter pumpNoise(clip="modelica://RumPakStd/Resources/Audio/Effects/bilge-pump.opus",
      drive="drain",referenceDistance=10,maxDistance=40,
      curve=[0,1,0;.05,1,.42]);
    parameter Control power(id="throttleLever",bank="Helm",label="Throttle",lowLabel="Astern",highLabel="Ahead",gesture="axis",
      key="KeyW",negativeKey="KeyS",alternate="ArrowUp",negativeAlternate="ArrowDown");
    parameter Control wheel(id="helmLever",bank="Helm",label="Helm",lowLabel="Starboard",highLabel="Port",gesture="axis",
      key="KeyA",negativeKey="KeyD",positiveLeft=true,alternate="ArrowLeft",negativeAlternate="ArrowRight");
    parameter Readout speed(outputName="speed",label="Speed",displayUnit="kt",factor=1.94384449244,precision=1);
    parameter Readout airFlow(outputName="apparent",label="");
    parameter Readout motorRunning(outputName="engineRunning",label="");
    parameter Readout starterTimer(outputName="starterRemaining",label="");
    parameter Readout engine(outputName="rpm",label="Engine",displayUnit="rpm");
    parameter Readout fuel(outputName="fuel",label="Fuel",displayUnit="L",precision=1);
    parameter Control anchor(id="lowerAnchor",label="Anchor",bank="Windlass",key="KeyC",activeLabel="Anchor down");
    parameter Readout rudder(outputName="wheelAngle",label="Steering",bank="Helm",factor=57.295779513,displayUnit="°",precision=1);
    parameter Readout wet(outputName="propellerWet",label="Prop immersed",bank="Helm",factor=100,displayUnit="%");
    parameter Readout useRate(outputName="burn",label="Fuel flow",bank="Helm",displayUnit="L/h",precision=1);
    parameter Readout depth(outputName="sounding",label="Depth",bank="Windlass",displayUnit="m",precision=1);
    parameter Readout chain(outputName="lineOut",label="Rode out",bank="Windlass",displayUnit="m",precision=1);
    parameter Readout pull(outputName="tension",label="Tension",bank="Windlass",displayUnit="N");
    parameter Readout grip(outputName="embedment",label="Anchor set",bank="Windlass",factor=100,displayUnit="%");
  parameter Rumoca.GUI.Control pump(id="bilgePump",bank="Bilge",label="Bilge pump",activeLabel="Pump running",key="KeyB");
  parameter Rumoca.GUI.Readout water(outputName="bilge",label="Water aboard",bank="Bilge",displayUnit="L",precision=1);
  parameter Rumoca.GUI.Readout pumpRate(outputName="drain",label="Pump flow",bank="Bilge",displayUnit="L/s",precision=2);
    parameter Control spot(id="searchlight",bank="Lights",label="Searchlight",key="KeyZ");
    parameter Control underwater(id="sternLights",bank="Lights",label="Underwater lights",key="KeyX");
    parameter Control pan(id="sweep",bank="Lights",label="Pan",lowLabel="Starboard",highLabel="Port",gesture="axis",
      key="KeyQ",negativeKey="KeyE",positiveLeft=true);
    parameter Control tilt(id="aim",bank="Lights",label="Tilt",lowLabel="Lower",highLabel="Raise",gesture="axis",
      key="KeyR",negativeKey="KeyF");
    parameter Control center(id="centerLamp",bank="Lights",label="Center searchlight",gesture="hold",key="KeyJ");
    parameter Readout yaw(outputName="lampYaw",label="Pan",displayUnit="°",factor=57.295779513,bank="Lights");
    parameter Readout elevation(outputName="lampElevation",label="Elevation",displayUnit="°",factor=57.295779513,bank="Lights");
    parameter Readout search(outputName="searchPower",label="");
    parameter Readout wash(outputName="sternPower",label="");
  end Powerboat;
end GUI;
