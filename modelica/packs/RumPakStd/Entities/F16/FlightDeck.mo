within RumPakStd.Entities.F16;
model FlightDeck "Instrument definitions for the simulated cockpit"
  import Rumoca.GUI.PanelKey;
  import Display = Rumoca.GUI.Flight;
  parameter Integer ink(min=0,max=16777215)=8191902 "HUD symbology, sRGB";
  parameter Integer inkOpacity(min=0,max=255)=240;
  parameter Display.KeyBank keys(keyPrefix="DeckKey", legendPrefix="DeckLegend",
    lampPrefix="DeckLamp", digits=3, keys=96, lamps=3, firstSwitch=65, lastSwitch=92, tapRadius=5);
  parameter Display.PilotLabels pilotLabels(powerStick="Throttle / yaw", controlStick="Pitch / roll",
    engine="Engine", park="Park", flaps="Alt flaps", brake="Brake", trim="Surface trim",
    holdBrake="Hold brakes", braking="Brakes applied", unloaded="Wheels unloaded", leadingEdge="LEF");
  parameter Display.CockpitLighting cockpit(lampColor="ffe3b5", floodColor="8dffac",
    lampIntensity=5.0, floodIntensity=0.58, lampRange=2.3, floodRange=1.7,
    lampAngle=0.38, lampPenumbra=0.83,
    tapeRed=1.0, tapeGreen=0.17, tapeBlue=0.003);
  parameter Display.TapeHousing tape(supply="DeckTapeSupply",takeUp="DeckTapeTakeUp",
    indicator="DeckTapeLight",window="DeckTapeGlass");
  parameter Display.TransportKey radioMenu(transportIndex=0,mesh="DeckTapeRadio",hint="Open Radio");
  parameter Display.TransportKey previousTrack(transportIndex=1,mesh="DeckTapePrevious",hint="Previous track");
  parameter Display.TransportKey playTrack(transportIndex=2,mesh="DeckTapePlay",hint="Play");
  parameter Display.TransportKey nextTrack(transportIndex=3,mesh="DeckTapeNext",hint="Next track");
  parameter Display.TransportKey stopTrack(transportIndex=4,mesh="DeckTapeStop",hint="Stop and rewind");
  parameter Display.TransportKey pauseTrack(transportIndex=5,mesh="DeckTapePause",hint="Pause or resume");
  parameter Display.Surface hud(displayIndex=0, transparent=true, mesh="HUDDisplay", width=960, height=720);
  parameter Display.Surface leftScreen(displayIndex=1, mesh="LeftDisplay", width=512, height=512);
  parameter Display.Surface rightScreen(displayIndex=2, mesh="RightDisplay", width=512, height=512);
  parameter Display.Surface dataEntry(displayIndex=3, mesh="DataDisplay", width=640, height=176);
  parameter Display.Surface leftConsole(displayIndex=4, mesh="ConsoleLeft", width=256, height=640);
  parameter Display.Surface rightConsole(displayIndex=5, mesh="ConsoleRight", width=256, height=640);

  parameter Display.Scale speedStrip(signal="airspeed", caption="KTAS", left=true,
    unsigned=true, numerator=3600, denominator=1852, step=10, spacing=30,
    x=218, y=360, width=122, height=50, tick=16, size=29, title=198, count=4);
  parameter Display.Scale heightStrip(signal="altitudeMSL", caption="MSL", left=false,
    unsigned=false, denominator=0.3048, step=100, spacing=30,
    x=742, y=360, width=122, height=50, tick=16, size=29, title=198, count=4);
  parameter Display.StripStyle strips(stroke=3.1, labelOffset=8, labelSize=22,
    labelClearance=11, inset=1, reducedSize=25, reduceAt=10000, titleSize=25,
    margin=11, arrowWidth=12, arrowHeight=9, arrowStroke=3.5);
  parameter Display.Heading compass(signal="hudHeading", x=480, y=593, step=5,
    spacing=12, count=3, width=94, height=46, size=29,
    majorStep=10, majorHeight=19, minorHeight=12, stroke=3.2, labelOffset=39, labelSize=26,
    boxOffset=15, margin=1, arrowWidth=10, arrowHeight=11, arrowStroke=3.5);
  parameter Display.Ladder pitchLadder(pitch="hudPitch", bank="hudBank",
    horizon="hudHorizon", spacing="hudLadderSpacing", x=480, y=360, left=241,
    top=76, right=719, bottom=506, aspect=1.16, step=5, gap=48, span=134,
    extent=216, label=178, size=25, count=2, stroke=3.3, hook=14, hookStroke=3,
    dashes=4, extra=10, duty=0.5833333333333333);
  parameter Display.FlightPath velocity(horizontal="hudFlightPathX", vertical="hudFlightPathY",
    speed="airspeed", minimum=8, radius=21, wing=49, fin=44, stroke=3.3);
  parameter Display.Approach guidance(lateral="localizer", vertical="glideSlope",
    localizer="localizerVisible", glide="glideSlopeVisible", active="ILS", idle="NAV",
    x=480, y=360, horizontal=120, downward=112, span=66, labelx=161, labely=584, size=26, stroke=3);
  parameter Display.Legend machNumber(signal="mach", prefix="M ", places=2, x=161, y=535, size=25);
  parameter Display.Legend clearance(signal="heightAboveAirport", suffix=" AGL",
    unsigned=true, divisor=0.3048, x=784, y=535, size=24);
  parameter Display.Legend hold(visible="autopilotEngaged", prefix="HOLD", x=784, y=584, size=26);
  parameter Display.Status cue(x=480, y=516, size=24, alertSize=26, incoming="match.incoming",
    count="match.missiles", rounds="match.rounds", lock="match.lock",
    warning="INBOUND", empty="GUN", selected="LOCK", acquiring="ACQ", ready="A-A",
    primary="X", secondary="G");

  parameter Display.Warning warning1(priority=1, signal="pullUpAlert", caption="PULL UP");
  parameter Display.Warning warning2(priority=2, signal="stallAlert", caption="STALL");
  parameter Display.Warning warning3(priority=3, signal="terrainAlert", caption="TERRAIN");
  parameter Display.Warning warning4(priority=4, signal="engineOutAlert", caption="ENGINE OUT");
  parameter Display.Warning warning5(priority=5, signal="gearSpeedAlert", caption="GEAR > 300 KCAS");
  parameter Display.Warning warning6(priority=6, signal="machSpeedAlert", caption="MACH > 2.05");
  parameter Display.Warning warning7(priority=7, signal="airframeSpeedAlert", caption="AIRFRAME > 800 KCAS");
  parameter Display.Warning warning8(priority=8, signal="gearAlert", caption="CHECK GEAR");
  parameter Display.Warning warning9(priority=9, signal="lowFuelAlert", caption="LOW FUEL");
  parameter Display.Warning warning10(priority=10, signal="holdOffAlert", caption="AP OFF");
  parameter Display.Warning warning11(priority=11, signal="altitudeAlert", caption="ALTITUDE");
  parameter Display.Warning warning12(priority=12, signal="airSpeedAlert", caption="AIRSPEED");
  parameter Display.Warning warning13(priority=13, signal="overSpeedAlert", caption="OVERSPEED", retrigger=true);

  parameter Rumoca.GUI.Annunciator brake(signal="brakeCommand", threshold=0.05,
    caption="BRAKE", x=480, y=148, width=166, height=52, textSize=32);
  parameter Rumoca.GUI.Visor visor(color=9043861, textSize=17, width=490,
    fadeStart=10, fadeEnd=19, speed="airspeed", altitude="altitudeMSL");
  parameter Display.VisorLayout headReference(crossRadius=10, lineWidth=1.5, outlineWidth=1.8, outlineOpacity=0.75,
    maxWidthFraction=0.92, tapeBelow=112, tapeFraction=0.21, tapeSpan=48,
    tapeExtent=16, tickStep=5, majorStep=10, majorHeight=10,
    speedFactor=3600, speedDivisor=1852, altitudeDivisor=0.3048, outline=203283);
  parameter Display.Sight sight(selectedRadius=0.55, otherRadius=0.32, lineWidth=1.8, selectedWidth=2.5,
    edgeInset=0.7, pointerLength=10, pointerHeight=14, corner=0.4, arm=0.53, ring=0.72,
    lockCaption="LOCK", outline=331284);
  parameter Rumoca.GUI.TeamRadio radio(receiver=2, channel=2, label="FALCON", tune="02 FOR FALCON", hint="COM 2 · Falcon flight on channel 02");
  parameter Rumoca.GUI.TeamRadio radio2(receiver=2, channel=3, label="VIPER", tune="03 FOR VIPER", hint="COM 2 · Viper flight on channel 03");
  parameter Display.Formation formation(title="Team flight", armament="Armament",
    edit="Choose teams, spawns, pilots and fidelity", add="Add aircraft", remove="Remove pilot",
    start="Start flight", practice="Practice flight", contest="Game only · Last team flying wins",
    team="Team", spawn="Spawn point", pilot="Pilot", owner="You", automatic="Auto",
    inherit="Auto follows the flight setting", firstTeam="Blue", secondTeam="Red",
    firstCallsign="Falcon", secondCallsign="Viper", firstWin="Blue wins", secondWin="Red wins",
    draw="Draw", rematch="Rematch", resetting="Resetting aircraft…",
    follow="Follow", following="Following", lost="Lost", names="Names", namesKey="KeyH",
    namesHint="Toggle player nameplates (H)", namesLabel="Player nameplates",
    inbound="Inbound", out="Out",
    outOfRange="Choose one to eight aircraft", unknownSeat="Unknown team, spawn or pilot for aircraft",
    occupied="Choose a different spawn point for each aircraft", noticeTime=2.6, radioGain=0.88);
  parameter Display.Training training(id="f16", label="F-16 · flight tracking",
    summary="Train roll, pitch and power corrections for the circuit pilot on the F-16 flight model. For game use only.",
    plant="RumPakStd.Entities.F16.Flight", world="RumPakStd.Worlds.PurdueAirport.World",
    entity="F16", spawn="clouds", pilot="circuit", controller="rl", dt=0.04,
    ticksPerDecision=5, decisionsPerRollout=6, maxCpuLanes=8, actions=3, features=9);
  parameter Display.PolicyAction rollAction(actionIndex=1, label="roll");
  parameter Display.PolicyAction pitchAction(actionIndex=2, label="pitch");
  parameter Display.PolicyAction throttleAction(actionIndex=3, label="throttle");
  parameter Display.PolicyFeature bias(featureIndex=1, label="bias");
  parameter Display.PolicyFeature bankError(featureIndex=2, label="bank error");
  parameter Display.PolicyFeature pathError(featureIndex=3, label="path error");
  parameter Display.PolicyFeature speedError(featureIndex=4, label="speed error");
  parameter Display.PolicyFeature bankRef(featureIndex=5, label="bank reference");
  parameter Display.PolicyFeature pathRef(featureIndex=6, label="path reference");
  parameter Display.PolicyFeature speedRef(featureIndex=7, label="speed reference");
  parameter Display.PolicyFeature powerGap(featureIndex=8, label="power gap");
  parameter Display.PolicyFeature drag(featureIndex=9, label="drag");
  parameter Display.Stream chaffCloud(sourceEvent="chaff",kind=6,count=28,intensity=.87);
  parameter Display.Stream flares(sourceEvent="flares",kind=5,count=7);
  parameter Display.Stream ember(sourceEvent="flares",kind=5,ember=true,seedScale=1);
  parameter Display.Stream sparks(sourceEvent="spark",also="detach",kind=3,count=10,intensity=.93);
  parameter Display.Stream flash(sourceEvent="spark",also="detach",kind=4,intensity=.65);
  parameter Display.Stream burst(sourceEvent="burst",kind=2,count=7,intensity=.6);
  parameter Display.Stream fragments(sourceEvent="burst",kind=3,count=24,intensity=.96);
  parameter Display.Stream smoke(sourceEvent="out",also="fuel",kind=0,count=27);
  parameter Display.Stream flame(sourceEvent="out",also="fuel",kind=2,count=17);
  parameter Display.Stream debris(sourceEvent="out",also="fuel",kind=3,count=45);
  parameter Display.Stream muzzle(sourceEvent="muzzle",kind=4,seedScale=1);
  parameter Display.Stream tracer(sourceEvent="tracer",kind=6,intensity=.88,seedScale=1);

  parameter Display.RadioCall radioCheck(eventName="check", perSeat=true, precedence=0, lifetime=25);
  parameter Display.RadioCall airborneCall(eventName="airborne", precedence=2, probability=0.61);
  parameter Display.RadioCall contactCall(eventName="contact", gate="contact", precedence=1, probability=0.49);
  parameter Display.RadioCall trackingCall(eventName="tracking", gate="tracking", precedence=2, probability=0.52, cooldown=10);
  parameter Display.RadioCall launchCall(eventName="launch", precedence=4, probability=0.75);
  parameter Display.RadioCall firingCall(eventName="guns", precedence=1, probability=0.25, cooldown=10);
  parameter Display.RadioCall incomingCall(eventName="incoming", gate="incoming", precedence=4, probability=0.85);
  parameter Display.RadioCall hitCall(eventName="hit", precedence=5, probability=0.79);
  parameter Display.RadioCall fireCall(eventName="fire", precedence=5, probability=0.92);
  parameter Display.RadioCall clearCall(eventName="clear", gate="clear", precedence=1, probability=0.41);
  parameter Display.RadioCall closeCall(eventName="close", gate="recovered", precedence=1, probability=0.56, lifetime=4, cooldown=35);
  parameter Display.RadioCall downCall(eventName="down", finalReport=true, precedence=4, probability=0.94, lifetime=6);
  parameter Display.RadioCall outCall(eventName="out", finalReport=true, precedence=3, probability=0.75, lifetime=4);
  parameter Display.RadioCall wonCall(eventName="won", precedence=2, probability=0.9, lifetime=8);
  parameter Rumoca.GUI.AirTraffic contacts(capacity=8, aircraftSize=32,
    trailCapacity=16, trailLength=25, teamTrailColor=11007231, opposingTrailColor=16758578,
    teamColor=7794687, opposingColor=16727619, contactColor=16771455, trackColor=9043861, lockColor=16724029,
    markerSize=32, rangeSize=13, rangeUnit="km");
  parameter Rumoca.GUI.ChartTracks tracks(labelSignal="name", groupSignal="team",
    symbolSize=17, labelWidth=58, labelHeight=17,
    silhouette=[50,0; 60,35; 100,64; 100,74; 60,64; 60,80; 75,93; 75,100;
                50,93; 25,100; 25,93; 40,80; 40,64; 0,74; 0,64; 40,35]);
  parameter Rumoca.GUI.ChartGroup blue(chartGroup=1, color="7ce5ff");
  parameter Rumoca.GUI.ChartGroup red(chartGroup=2, color="ff987d");
  parameter String launchLow="LB · Climb above 15 m";
  parameter String launchWait="LB · Rack cycling";
  parameter String launchEmpty="LB · No missiles left";
  parameter String armOff="Armament off · Players → Team flight";
  parameter String armOn="Armament on · RB gun · LB missile";
  parameter String modeKey="A-A";
  parameter String flyMatch="Fly 2 vs 2 · Runway start";
  parameter String watchMatch="Watch 2 vs 2 · All controllers";
  parameter String modeHint="A-A · Show armament on the left display";
  parameter PanelKey missile(slot=6, page="Stores", caption="MSL", action="missile",
    key="KeyQ", alternate="PadLB", label="Missile · straight unless locked");
  parameter PanelKey cannon(slot=7, page="Stores", caption="GUN", action="cannon",
    key="KeyR", alternate="PadRB", label="Cannon", gesture="hold");
  parameter PanelKey chaff(slot=8, page="Stores", caption="CHF", action="chaff",
    key="Comma", alternate="PadX", label="Chaff");
  parameter PanelKey flare(slot=9, page="Stores", caption="FLR", action="flare",
    key="Period", alternate="PadB", label="Flares");

  parameter Display.Deck controller(bezelCount=20, left="Camera", right="Map",
    gamePage="Stores", returnPage="Flight", gameSignal="match.armed", teamSignal="match.team",
    home="Status", listPage="List", inputPage="Heading", editorCapacity=5, step=5,
    initialChannel=1, initialCode=1200, adjustment=0.25, backlight=0.75,
    consoleBase=0.23, consoleDimmer=0.7, consoleFlood=0.25);

  parameter Display.PageStep cameraPage(sequence=1, page="Camera");
  parameter Display.PageStep flightPage(sequence=2, page="Flight");
  parameter Display.PageStep mapPage(sequence=3, page="Map", highlight=2);
  parameter Display.PageStep approachPage(sequence=4, page="Guidance", highlight=3);
  parameter Display.PageStep fuelPage(sequence=5, page="Fuel", highlight=4);
  parameter Display.PageStep systemsPage(sequence=6, page="Systems", highlight=5);
  parameter Display.PageStep storesPage(sequence=7, page="Stores", game=true, highlight=13);

  parameter Display.RangeStep range1(rangeIndex=1, radius=1);
  parameter Display.RangeStep range2(rangeIndex=2, radius=3, limit=3600);
  parameter Display.RangeStep range3(rangeIndex=3, radius=5, limit=7100);
  parameter Display.RangeStep range4(rangeIndex=4, radius=10, limit=14100);
  parameter Display.RangeStep range5(rangeIndex=5, radius=20, limit=1e30);
  parameter Display.RangeStep range6(rangeIndex=6, radius=40);
  parameter Display.RangeStep range7(rangeIndex=7, radius=80);

  parameter Display.EntryPage homePage(entryId="Status", sequence=1);
  parameter Display.EntryPage vhf(entryId="Com1", sequence=2, shortcut=5, caption="VHF", prefix="CH ",
    digits=2, minimum=1, maximum=20, hint="CHANNEL 1-20");
  parameter Display.EntryPage uhf(entryId="Com2", sequence=3, shortcut=6, caption="UHF", prefix="CH ",
    digits=2, minimum=1, maximum=20, hint="CHANNEL 1-20");
  parameter Display.EntryPage squawk(entryId="Code", sequence=4, shortcut=7, caption="IFF",
    digits=4, fixedOctal=true, maximum=7777, hint="CODE 0000-7777");
  parameter Display.EntryPage menuPage(entryId="List");
  parameter Display.EntryPage headingEntry(entryId="Heading", sequence=5, shortcut=1,
    caption="HDG", digits=3, maximum=360, period=360, hint="REF 000-360");
  parameter Display.EntryPage courseEntry(entryId="Course", sequence=6, shortcut=2,
    caption="CRS", digits=3, maximum=360, period=360, hint="REF 000-360");
  parameter Display.EntryPage speedEntry(entryId="Speed", sequence=7, shortcut=3,
    caption="TAS", digits=3, maximum=2000, hint="REF KTAS");
  parameter Display.EntryPage altitudeEntry(entryId="Altitude", sequence=8, shortcut=4,
    caption="ALT", digits=3, maximum=80000, hint="REF FT MSL");
  parameter Display.EntryPage fuelData(entryId="Fuel", sequence=9, shortcut=8);
  parameter Display.EntryPage trimData(entryId="Trim", sequence=10, shortcut=9);
  parameter Display.EntryPage towerData(entryId="Tower", sequence=11, submit="KeyT");

  parameter Display.Lens masterLens(lensIndex=0, master=true);
  parameter Display.Lens fuelLens(lensIndex=1, first="lowFuelAlert");
  parameter Display.Lens gearLens(lensIndex=2, first="gearAlert", second="gearSpeedAlert", third="gearMotion");

  parameter Display.Button key01(position=1, action="TogglePage", target="Camera", alternate="Flight", caption="IR",
    activeCaption="FLT", label="Forward camera / flight instruments");
  parameter Display.Button key02(position=2, action="Show", target="Map", caption="MAP", label="Moving map");
  parameter Display.Button key03(position=3, action="Show", target="Guidance", caption="ILS", label="ILS guidance");
  parameter Display.Button key04(position=4, action="Show", target="Fuel", caption="QTY", label="Fuel and endurance");
  parameter Display.Button key05(position=5, action="Show", target="Systems", caption="SYS", label="System status");
  parameter Display.Button key06(position=6, action="Brighter", caption="B+", label="Brighter");
  parameter Display.Button key07(position=7, action="Dimmer", caption="B-", label="Dimmer");
  parameter Display.Button key08(position=8, action="ZoomOut", target="Map", caption="R+", label="Increase map range");
  parameter Display.Button key09(position=9, action="ZoomIn", target="Map", caption="R-", label="Decrease map range");
  parameter Display.Button key10(position=10, indicator=false, action="Entry", target="Heading", caption="H",
    label="Heading reference");
  parameter Display.Button key11(position=11, indicator=false, action="Entry", target="Altitude", caption="ALT",
    label="Altitude reference");
  parameter Display.Button key12(position=12, indicator=false, action="Entry", target="Speed", caption="SPD",
    label="Airspeed reference");
  parameter Display.Button key13(position=13, action="Next", caption="PG", label="Next page");
  parameter Display.Button key14(position=14, action="Swap", caption="XCH", label="Swap displays");
  parameter Display.Button key15(position=15, action="Power", caption="PWR", label="Display power");
  parameter Display.Button key16(position=16, action="Metric", caption="SI", activeCaption="US",
    label="Metric / aviation units");
  parameter Display.Button key17(position=17, action="TrackUp", target="Map", caption="T", activeCaption="N",
    label="Track up / north up");
  parameter Display.Button key18(position=18, action="Reset", caption="RST", label="Reset display");
  parameter Display.Button key19(position=19, action="Simple", caption="DCL", label="Reduce symbology");
  parameter Display.Button key20(position=20, action="Test", caption="TST", label="Display test");
  parameter Display.Button key41(position=41, action="Entry", target="Com1", label="COM 1 channel");
  parameter Display.Button key42(position=42, action="Entry", target="Com2", label="COM 2 channel");
  parameter Display.Button key43(position=43, action="Entry", target="Code", label="Transponder code");
  parameter Display.Button key44(position=44, action="Entry", target="List", label="Reference list");
  parameter Display.Button key45(position=45, action="Primary", target="Flight", alternate="Map",
    label="Flight instruments and map");
  parameter Display.Button key46(position=46, action="Pair", target="Camera", alternate="Guidance",
    label="Forward camera and guidance");
  parameter Display.Button key47(position=47, action="Type", target="1", label="1");
  parameter Display.Button key48(position=48, action="Type", target="2", label="2");
  parameter Display.Button key49(position=49, action="Type", target="3", label="3");
  parameter Display.Button key50(position=50, action="Type", target="R", label="Recall / delete digit");
  parameter Display.Button key51(position=51, action="Type", target="4", label="4");
  parameter Display.Button key52(position=52, action="Type", target="5", label="5");
  parameter Display.Button key53(position=53, action="Type", target="6", label="6");
  parameter Display.Button key54(position=54, action="Type", target="E", label="Enter");
  parameter Display.Button key55(position=55, action="Type", target="7", label="7");
  parameter Display.Button key56(position=56, action="Type", target="8", label="8");
  parameter Display.Button key57(position=57, action="Type", target="9", label="9");
  parameter Display.Button key58(position=58, action="Type", target="0", label="0");
  parameter Display.Button key59(position=59, indicator=false, action="Intensity", label="HUD intensity");
  parameter Display.Button key60(position=60, indicator=false, action="Backlight", label="Integral backlighting");
  parameter Display.Button key61(position=61, action="Gain", label="Camera gain");
  parameter Display.Button key62(position=62, action="Contrast", label="Camera contrast");
  parameter Display.Button key63(position=63, action="Acknowledge", label="Acknowledge master caution");
  parameter Display.Button key64(position=64, action="Sequence", label="Sequence data page");
  parameter Display.Button key65(position=65, caption="MASTER", action="Send", target="KeyL", signal="exteriorLightCommand",
    label="Exterior lights · L");
  parameter Display.Button key66(position=66, caption="NAV", action="Send", target="KeyN", signal="positionLightCommand",
    label="Position lights · N");
  parameter Display.Button key67(position=67, caption="STROBE", action="Send", target="KeyZ", signal="strobeCommand",
    label="Strobes · Z");
  parameter Display.Button key68(position=68, caption="RECOG", action="Send", target="KeyU", signal="recognitionCommand",
    label="Recognition lights · U");
  parameter Display.Button key69(position=69, caption="LAMP", action="Lamp", keyCode="KeyI",
    withShift=true, label="Flashlight");
  parameter Display.Button key70(position=70, caption="FLOOD", action="Flood", label="Console flood");
  parameter Display.Button key71(position=71, caption="SIMPLE", action="Declutter", label="Simplified HUD");
  parameter Display.Button key72(position=72, caption="MFD", action="Brightness", label="Display brightness");
  parameter Display.Button key73(position=73, action="Acknowledge", label="Acknowledge master caution");
  parameter Display.Button key74(position=74, action="Swap", label="Swap displays");
  parameter Display.Button key75(position=75, action="Declutter", label="Simplified HUD");
  parameter Display.Button key76(position=76, action="Send", target="KeyT", signal="towerTransmission",
    label="Call tower · T");
  parameter Display.Button key77(position=77, action="Send", target="KeyG", signal="gearCommand",
    label="Landing gear · G");
  parameter Display.Button key78(position=78, action="Send", target="KeyB", signal="brakeCommand",
    label="Parking brake · B");
  parameter Display.Button key79(position=79, action="Send", target="KeyF", signal="flapCommand",
    label="Alternate flaps · F");
  parameter Display.Button key80(position=80, action="Send", target="KeyC", signal="canopyCommand",
    label="Canopy · C");
  parameter Display.Button key81(position=81, action="Send", target="KeyE", signal="engineCutoffCommand",
    inverted=true, label="Engine · E");
  parameter Display.Button key82(position=82, action="Send", target="KeyX", signal="sasCommand",
    label="Stability augmentation · X");
  parameter Display.Button key83(position=83, action="Send", target="KeyJ", signal="headingHoldActive",
    label="Heading hold · J");
  parameter Display.Button key84(position=84, action="Send", target="KeyY", signal="altitudeHoldActive",
    label="Altitude hold · Y");
  parameter Display.Button key85(position=85, action="Entry", target="Com1", label="COM 1 channel");
  parameter Display.Button key86(position=86, action="Entry", target="Com2", label="COM 2 channel");
  parameter Display.Button key87(position=87, action="Entry", target="List", label="Reference list");
  parameter Display.Button key88(position=88, action="RightToggle", target="Map", alternate="Guidance",
    keyCode="KeyI", label="Map / ILS");
  parameter Display.Button key89(position=89, action="Send", target="KeyK", signal="autopilotEngaged",
    label="Heading and altitude hold · K");
  parameter Display.Button key90(position=90, action="Intensity", label="HUD intensity");
  parameter Display.Button key91(position=91, action="TestAll", label="Test lamps");
  parameter Display.Button key92(position=92, action="Backlight", label="Integral backlighting");
  parameter Display.Button key93(position=93, action="Encoder", target="Heading", label="Heading reference");
  parameter Display.Button key94(position=94, action="RightNext", target="Map", label="Navigation display mode");
  parameter Display.Button key95(position=95, action="Entry", target="Fuel", label="Fuel quantity");
  parameter Display.Button key96(position=96, action="Encoder", target="Course", label="Course reference");

  parameter Display.PanelInks palette(normal=9174945, bright=14611682, dim=331795, accent=9035509,
    caution=16760391, console=1778216, separator=5726822);
  parameter Display.EntryLayout scratch(background=265484, x=320, y=32, spacing=56,
    size=40, fit=727, missing="---", invalid="INVALID  RCL", before="[", after="]");
  parameter Display.Console port(firstButton=65, label=80, knob=192, top=80, spacing=160,
    radius=45, weight=2, captionOffset=20, valueOffset=19, captionSize=22, valueSize=21,
    separatorX=16, separatorWidth=224, separatorHeight=2, enabled="ON", disabled="OFF");
  parameter Display.Console starboard(firstButton=69, label=176, knob=64, top=80, spacing=160,
    radius=45, weight=2, captionOffset=20, valueOffset=19, captionSize=22, valueSize=21,
    separatorX=16, separatorWidth=224, separatorHeight=2, enabled="ON", disabled="OFF");

  parameter Display.Number speedValue(signal="airspeed", factor=3600, divisor=1852,
    suffix=" KT", convertible=true, metricSuffix=" M/S");
  parameter Display.Number altitudeValue(signal="altitudeMSL", divisor=0.3048,
    suffix=" FT", convertible=true, metricSuffix=" M");
  parameter Display.Number bearing(signal="hudHeading", padding=3, zeroPad=true, modulo=360);
  parameter Display.Number machValue(signal="mach", places=2);
  parameter Display.Number power(signal="exhaustPower", factor=100, suffix="%");
  parameter Display.Number powerEntry(signal="exhaustPower", factor=100, suffix="%", padding=3);
  parameter Display.Number fuelMass(signal="fuelRemaining", divisor=0.45359237,
    suffix=" LB", convertible=true, metricSuffix=" KG");
  parameter Display.Number fuelRate(signal="fuelFlow", factor=3600, divisor=0.45359237,
    suffix=" LB/H", convertible=true, metricFactor=3600, metricSuffix=" KG/H");
  parameter Display.Number duration(signal="endurance", divisor=60, suffix=" MIN", places=1);
  parameter Display.Number gross(signal="grossMass", divisor=0.45359237,
    suffix=" LB", convertible=true, metricSuffix=" KG");
  parameter Display.Number burner(signal="afterburner", factor=100, suffix="%");
  parameter Display.Number brakePercent(signal="brakeCommand", factor=100, suffix="%");
  parameter Display.Number leadingEdge(signal="leadingEdgeAngle", factor=57.2957795131, suffix=" DEG", places=1);
  parameter Display.Number trailingEdge(signal="flapExtension", factor=20, suffix=" DEG", places=1);
  parameter Display.Number elevator(signal="elevatorTrim", suffix=" DEG", places=2, signed=true);
  parameter Display.Number rudder(signal="rudderTrim", suffix=" DEG", places=2, signed=true);
  parameter Display.Number approachDistance(signal="runwayDistance", divisor=1852, suffix=" NM", places=1);
  parameter Display.Number scaleValue(signal="chart.radius", suffix=" NM",
    convertible=true, metricFactor=1.852, metricPlaces=1, metricSuffix=" KM");
  parameter Display.Number rounds(signal="match.rounds");
  parameter Display.Number chaffCount(signal="match.chaff");
  parameter Display.Number flareCount(signal="match.flares");
  parameter Display.State gear(signal="landingGearExtension", lower=0.01, upper=0.99, low="UP", middle="MOV", high="DN");
  parameter Display.State tower(signal="towerTransmission", lower=0, upper=0, low="STANDBY", middle="STANDBY", high="TRANSMITTING");

  parameter Display.Row engineRow(onPage="Status", dataPage=true, x=320, y=32, size=40,
    caption="PWR ", first="powerEntry", separator=" GEAR ", second="gear");
  parameter Display.Row parkedRow(onPage="Status", dataPage=true, x=320, y=88, size=40,
    first="fuelMass", separator="  ", second="brake", visible="Braking");
  parameter Display.Row fuelRow(onPage="Status", dataPage=true, x=320, y=88, size=40,
    caption="FUEL ", first="fuelMass", visible="Released");
  parameter Display.Row headingRow(onPage="Status", dataPage=true, x=320, y=144, size=40,
    caption="M ", first="machValue", separator=" HDG ", second="bearing");
  parameter Display.Row listA(onPage="List", dataPage=true, x=320, y=32, size=40, caption="1 HDG 2 CRS 3 SPD");
  parameter Display.Row listB(onPage="List", dataPage=true, x=320, y=88, size=40, caption="4 ALT 5 VHF 6 UHF");
  parameter Display.Row listC(onPage="List", dataPage=true, x=320, y=144, size=40, caption="7 IFF 8 QTY 9 TRM");
  parameter Display.Row fuelA(onPage="Fuel", dataPage=true, x=320, y=32, size=40, caption="FUEL ", first="fuelMass");
  parameter Display.Row fuelB(onPage="Fuel", dataPage=true, x=320, y=88, size=40, first="fuelRate");
  parameter Display.Row fuelC(onPage="Fuel", dataPage=true, x=320, y=144, size=40, caption="EST ", first="duration");
  parameter Display.Row trimA(onPage="Trim", dataPage=true, x=320, y=32, size=40, caption="ELEVATOR TRIM");
  parameter Display.Row trimB(onPage="Trim", dataPage=true, x=320, y=88, size=40, first="elevator");
  parameter Display.Row trimC(onPage="Trim", dataPage=true, x=320, y=144, size=40, caption="RUD ", first="rudder");
  parameter Display.Row towerA(onPage="Tower", dataPage=true, x=320, y=32, size=40, caption="TOWER");
  parameter Display.Row towerB(onPage="Tower", dataPage=true, x=320, y=88, size=40, first="tower");
  parameter Display.Row towerC(onPage="Tower", dataPage=true, x=320, y=144, size=40, caption="ENTR TO CALL");

  parameter Display.Row cameraLabel(onPage="Camera", x=94, y=68, size=24, caption="IR", pen="White");
  parameter Display.Row cameraSpeed(onPage="Camera", x=363, y=68, size=24, first="speedValue", pen="White");
  parameter Display.Row cameraAltitude(onPage="Camera", x=345, y=440, size=24, first="altitudeValue", pen="White");
  parameter Display.Row flightSpeed(onPage="Flight", x=256, y=66, size=25,
    first="speedValue", separator="   ", second="altitudeValue");
  parameter Display.Row flightHeading(onPage="Flight", x=256, y=442, size=25,
    caption="HDG ", first="bearing", separator="  M ", second="machValue");
  parameter Display.Row mapRange(onPage="Map", x=133, y=440, size=24, first="scaleValue", pen="White");
  parameter Display.Row mapCourse(onPage="Map", x=386, y=440, size=24, first="bearing", pen="White");
  parameter Display.Row glideDistance(onPage="Guidance", x=256, y=443, size=24,
    first="approachDistance", visible="Nonnegative");

  parameter Display.Row qtyTitle(onPage="Fuel", x=256, y=79, size=27, caption="FUEL", pen="White");
  parameter Display.Row qtyMass(onPage="Fuel", x=256, y=149, size=27, caption="QTY ", first="fuelMass");
  parameter Display.Row qtyRate(onPage="Fuel", x=256, y=219, size=27, first="fuelRate");
  parameter Display.Row qtyTime(onPage="Fuel", x=256, y=289, size=27, caption="EST ", first="duration");
  parameter Display.Row qtyGross(onPage="Fuel", x=256, y=359, size=27, caption="GROSS ", first="gross");
  parameter Display.Row qtyPower(onPage="Fuel", x=256, y=429, size=27, caption="AB ", first="burner");
  parameter Display.Row sysTitle(onPage="Systems", x=256, y=79, size=27, caption="SYSTEMS", pen="White");
  parameter Display.Row sysPower(onPage="Systems", x=256, y=149, size=27, caption="PWR ", first="power");
  parameter Display.Row sysGear(onPage="Systems", x=256, y=219, size=27, caption="GEAR ", first="gear");
  parameter Display.Row sysBrake(onPage="Systems", x=256, y=289, size=27, caption="BRAKES ", first="brakePercent");
  parameter Display.Row sysLeading(onPage="Systems", x=256, y=359, size=27, caption="LEF ", first="leadingEdge");
  parameter Display.Row sysTrailing(onPage="Systems", x=256, y=429, size=27, caption="TEF ", first="trailingEdge");
  parameter Display.Row airTitle(onPage="Stores", x=256, y=66, size=27, caption="AIR - AIR", pen="White");
  parameter Display.Row airRounds(onPage="Stores", x=256, y=229, size=29, caption="GUN  ", first="rounds", pen="White");
  parameter Display.Row airCounter(onPage="Stores", x=256, y=272, size=26,
    caption="CHAFF ", first="chaffCount", separator="   FLR ", second="flareCount");

  parameter Display.Bezel rim(start=78, spacing=89, insetX=30, insetY=19, size=19,
    advance=17, padding=6, height=30, background=3336, opacity=190);
  parameter Display.TestPattern testCard(bars=8, increment=30, top=52, height=404,
    x=256, y=256, radius=180, weight=3, size=34, caption="DISPLAY TEST");
  parameter Display.Camera camera(x=256, y=256, radius=13, weight=2.5, gap=24, arm=72, stroke=2.8,
    fov=34, forward=7.9, depression=0.065, nearPlane=0.5, farPlane=20000, pixels=256, periodMs=110, slowPeriodMs=220);
  parameter Display.Attitude attitude(bank="hudBank", pitch="hudPitch", x=256, y=256, limit=25, scale=5,
    left=64, top=96, right=448, bottom=416, marks=4, step=10, horizon=168, tick=62, weight=3,
    label=101, size=21, gap=12, span=85, stroke=4, radius=7);
  parameter Display.CompassRose rose(heading="hudHeading", north="N", x=256, y=256, radius=256,
    nearRing=102, farRing=193, weight=1.8, ringColor=11197933, opacity=164, course=178, line=3, label=196,
    size=23, angle=142, wing=22, nose=27, tail=6, stroke=5, clipX=189, clipY=173);
  parameter Display.Deviation deviation(caption="ILS", course="  CRS ", lateral="localizer", vertical="glideSlope",
    localizer="localizerVisible", glide="glideSlopeVisible", locFlag="LOC", gsFlag="GS",
    x=256, y=256, top=70, title=26, radius=146, weight=2, dot=5, spacing=48,
    count=2, span=118, stroke=4, locX=129, gsX=385, flagY=124, flagSize=21);

  parameter Display.Inventory inventory(name="AIM-9X", count="match.missiles", rack="match.rack",
    lock="match.lock", incoming="match.incoming", tracked="match.tracked", empty="EMPTY", ready="READY",
    acquiring="ACQ", selected="LOCK", warning="INBOUND", caution="TRACKED", x=256, y=114, size=29,
    alertY=438, alertSize=26, start=86, spacing=68, baseline=192, scale=1, unloaded=4089688,
    separator=298, halfWidth=191);
  parameter Display.Station station1(stationIndex=1, bit=0);
  parameter Display.Station station2(stationIndex=2, bit=2);
  parameter Display.Station station3(stationIndex=3, bit=4);
  parameter Display.Station station4(stationIndex=4, bit=5);
  parameter Display.Station station5(stationIndex=5, bit=3);
  parameter Display.Station station6(stationIndex=6, bit=1);
  parameter Display.MeterStyle bar(width=58, height=6, offset=15, background=4739407, size=22, full=100);
  parameter Display.Meter wingL(signal="match.leftWing", caption="LW", meterX=91, meterY=328, rosterIndex=1, rosterLabel="L wing");
  parameter Display.Meter wingR(signal="match.rightWing", caption="RW", meterX=182, meterY=328, rosterIndex=2, rosterLabel="R wing");
  parameter Display.Meter tailL(signal="match.leftTail", caption="LT", meterX=273, meterY=328, rosterIndex=3, rosterLabel="L tail");
  parameter Display.Meter tailR(signal="match.rightTail", caption="RT", meterX=364, meterY=328, rosterIndex=4, rosterLabel="R tail");
  parameter Display.Meter fin(signal="match.fin", caption="FIN", meterX=91, meterY=382, rosterIndex=5, rosterLabel="Fin");
  parameter Display.Meter engine(signal="match.engine", caption="ENG", meterX=182, meterY=382, rosterIndex=6, rosterLabel="Engine");
  parameter Display.Meter tank(signal="match.tank", caption="TNK", meterX=273, meterY=382, rosterIndex=7, rosterLabel="Tank");
  parameter Display.Meter health(signal="match.health", caption="HP", meterX=364, meterY=382);
end FlightDeck;
