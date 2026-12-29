within RumPakStd.Entities.Hobie16;
model Controls "Hobie 16 helm, deck controls and movable crew"
  extends RumPakStd.GUI.Sailing(sailPage(detail="Downhaul, outhaul and sail aerodynamics"));
  parameter Rumoca.GUI.DisplacementWake wake(sourceField="system.bowSources",
    headingField="system.heading",forwardField="system.surge",lateralField="system.sway");
  parameter Rumoca.GUI.Control luff(id="downhaul",label="Downhaul",gesture="ramp",bank="Sail trim",key="KeyR",negativeKey="KeyF",neutral=.5,gain=.4);
  parameter Rumoca.GUI.Control outhaul(id="outhaul",label="Mainsail outhaul",gesture="ramp",bank="Sail trim",key="KeyT",negativeKey="KeyG",neutral=.65,gain=.4);
  parameter Rumoca.GUI.Readout downhaulLoad(outputName="system.downhaulTension",label="Downhaul load",bank="Sail trim",displayUnit="N");
  parameter Rumoca.GUI.Readout clewTravel(outputName="system.mainClewOffset",label="Clew offset",bank="Sail trim",displayUnit="cm",factor=100,precision=1);
  parameter Rumoca.GUI.Readout halyardLoad(outputName="system.jibHalyardTension",label="Halyard load",bank="Deck",displayUnit="N");
  parameter Rumoca.GUI.Paths mainFalls(pointArray="system.sheets",layout="sheet",strips=6,knots=33,radius=.0046,
    color=11252414,alternate=9607589,replaces="Mainsheet1,Mainsheet2,Mainsheet3,Mainsheet4,Mainsheet5");
  parameter Rumoca.GUI.Paths jibFalls(pointArray="system.sheets",layout="sheet",first=7,strips=4,knots=33,radius=.004,
    color=11876140,alternate=12998725,replaces="PortJibSheet1,PortJibSheet2,StarboardJibSheet1,StarboardJibSheet2");
  parameter Rumoca.GUI.Paths pads(pointArray="system.tapePads",layout="frames",strips=8,knots=2,
    anchors="Round main telltale sail tape,Round main telltale sail tape.001,Round main telltale sail tape.002,Round main telltale sail tape.003,Round jib telltale sail tape,Round jib telltale sail tape.001,Round jib telltale sail tape.002,Round jib telltale sail tape.003");
  parameter Rumoca.GUI.Paths portTufts(pointArray="system.portTufts",layout="vertices",knots=24,surface="Port yarns");
  parameter Rumoca.GUI.Paths starboardTufts(pointArray="system.starboardTufts",layout="vertices",knots=24,surface="Starboard yarns");
  parameter Rumoca.GUI.Paths spar(pointArray="system.spine",layout="mast",surface="Hobie mast",knots=560);
  parameter Rumoca.GUI.Paths adjusters(pointArray="system.hardware",layout="axes",knots=3,strips=4,
    anchors="Pivoting forestay adjuster,Sliding gooseneck,Rotating mast heel,Mesh_101");
  parameter Rumoca.GUI.Paths eyes(pointArray="system.hardware",layout="axes",knots=3,strips=6,first=5,
    anchors="Mesh_105,Mesh_105.001,Mesh_105.002,Mesh_105.003,Mesh_105.004,Mesh_105.005");
  parameter Rumoca.GUI.Paths swages(pointArray="system.hardware",layout="axes",knots=3,strips=6,first=5,
    anchors="Mesh_106,Mesh_106.001,Mesh_106.002,Mesh_106.003,Mesh_106.004,Mesh_106.005");
  parameter Rumoca.GUI.Paths bridleTapes(pointArray="system.streamers",strips=2,knots=5,radius=.0055,
    color=13123140,alternate=6010995,ribbon=true);
  parameter Rumoca.GUI.Paths halyards(pointArray="system.running",strips=2,knots=2,radius=.0035,
    color=3617585,alternate=15190108,replaces="Forestay take-up shock cord,Jib head halyard");
  parameter Rumoca.GUI.Paths tackLines(pointArray="system.running",first=3,strips=3,knots=2,radius=.0028,
    color=10233898,alternate=10233898,replaces="Mesh_98,Mesh_99,Mesh_100");
  parameter Rumoca.GUI.Paths clewLine(pointArray="system.running",first=6,knots=2,radius=.0034,
    color=15853510,replaces="Mesh_96");
  parameter Rumoca.GUI.Paths loadedStay(pointArray="system.luffWire",knots=6,radius=.0025,color=5462612);
  parameter Rumoca.GUI.Paths stays(pointArray="system.wires",strips=3,knots=3,radius=.0025,
    color=5462612,alternate=5462612,replaces="Forestay,Port sidestay,Starboard sidestay");
  parameter Rumoca.GUI.Paths mainPanels(pointArray="system.mainCloth",layout="grid",
    surface="Mainsail",layer="sailPanels",caption="Main",strips=10,knots=4,color=6813415,alternate=16766303);
  parameter Rumoca.GUI.Paths jibPanels(pointArray="system.jibPanels",layout="grid",
    layer="sailPanels",caption="Jib",strips=6,knots=4,color=8247551,alternate=16766303);
  parameter Rumoca.GUI.Paths jibSkin(pointArray="system.jibCloth",layout="vertices",knots=25,surface="Jib");
  parameter Rumoca.GUI.Paths pins(pointArray="system.fittings",layout="vertices",knots=15,
    anchors="Mainsheet traveler car,PortJibCar,StarboardJibCar,Main batten tip,Main batten tip.001,Main batten tip.002,Main batten tip.003,Main batten tip.004,Main batten tip.005,Main batten tip.006,Main batten tip.007,Jib batten tip,Jib batten tip.001,Jib batten tip.002,Jib batten tip.003");
  parameter Rumoca.GUI.Paths sections(pointArray="system.sections",strips=12,knots=8,
    layer="hullSections",caption="Hull section",color=4835811,alternate=9883325);
  parameter Rumoca.GUI.Paths pressure(pointArray="system.loads",layout="vectors",strips=2,
    layer="showLoads",caption="Sail force",names="Main air load,Jib air load",
    readings="system.strength",displayUnit="N",color=16765613,alternate=16765613);
  parameter Rumoca.GUI.Paths pull(pointArray="system.loads",layout="vectors",first=3,strips=3,
    layer="showLoads",caption="Sheet force",names="Mainsheet,Port jib sheet,Starboard jib sheet",
    readings="system.strength",displayUnit="N",color=16743291,alternate=16743291);
  parameter Rumoca.GUI.Paths reaction(pointArray="system.loads",layout="vectors",first=6,strips=4,
    layer="showLoads",caption="Foil force",names="Port hull,Port rudder,Starboard hull,Starboard rudder",
    readings="system.strength",displayUnit="N",color=8183807,alternate=8183807);
  parameter Rumoca.GUI.Paths twist(pointArray="system.moments",layout="vectors",strips=2,knots=13,
    layer="showMoments",caption="Sheet moment",names="Boom moment,Jib moment",
    readings="system.torques",displayUnit="N m",color=16746179,alternate=16746179);
  parameter Rumoca.GUI.Paths mainPressure(pointArray="system.panelForces",layout="vectors",strips=27,
    layer="panelPressure",caption="Main panel",readings="system.pressureJump",displayUnit="Pa",
    color=11139702,alternate=11139702);
  parameter Rumoca.GUI.Paths jibPressure(pointArray="system.panelForces",layout="vectors",first=28,strips=15,
    layer="panelPressure",caption="Jib panel",readings="system.pressureJump",displayUnit="Pa",
    color=11139702,alternate=11139702);
  parameter Rumoca.GUI.Paths air(pointArray="system.airFlow",layout="vectors",strips=2,
    layer="airFlow",caption="Apparent wind",names="Main wind,Jib wind",readings="system.windSpeed",
    displayUnit="m/s",color=10193407,alternate=10193407);
  parameter Rumoca.GUI.Paths current(pointArray="system.currentFlow",layout="vectors",strips=2,
    layer="currentFlow",caption="Water velocity",names="Drift,Drift + waves",readings="system.waterSpeed",
    displayUnit="m/s",color=7390183,alternate=16763989);
  parameter Rumoca.GUI.Paths waterline(pointArray="system.waterline",strips=2,knots=12,
    layer="pontoons",caption="Water station",names="Port water,Starboard water",color=16767903,alternate=16767903);
  parameter Rumoca.GUI.Paths mast(pointArray="system.rigContactCapsules",layout="segments",
    layer="rigLines",caption="Mast",strips=7,color=16186367);
  parameter Rumoca.GUI.Paths wires(pointArray="system.rigContactCapsules",layout="segments",
    layer="rigLines",caption="Shrouds and forestay",first=8,strips=6,color=14462719,alternate=14462719);
  parameter Rumoca.GUI.Paths portBlade(pointArray="system.blades",layout="grid",strips=9,knots=2,
    layer="foilPanels",caption="Port rudder",color=5501950,alternate=5501950);
  parameter Rumoca.GUI.Paths starboardBlade(pointArray="system.blades",layout="grid",strips=9,knots=2,
    layer="foilPanels",caption="Starboard rudder",first=19,color=5501950,alternate=5501950);
  parameter Rumoca.GUI.Paths boom(pointArray="system.rigContactCapsules",layout="segments",
    layer="rigLines",caption="Boom",first=20,color=16186367);
  parameter Rumoca.GUI.Paths crossbars(pointArray="system.rigContactCapsules",layout="segments",
    layer="rigLines",caption="Bridle and beams",first=21,strips=8,color=12188560,alternate=12188560);
  parameter Rumoca.GUI.Page deckPage(bankName="Deck",heading="Deck",detail="Travelers, jib trim and tack assist");
  parameter Rumoca.GUI.Page crewPage(bankName="Crew",heading="Crew",detail="Move crew weight across the hulls");
  parameter Rumoca.GUI.Paths weight(pointArray="system.crewCentre",layout="vertices",knots=1,
    anchors="CrewCentre",anchorGate="crewVisible");
  parameter Rumoca.GUI.ManualAxis mainCar(axisCommand="traveler",manualInput="deckManual",
    positionReadout="actualMainCar",maximumKey="KeyC");
  parameter Rumoca.GUI.ManualAxis jibCar(axisCommand="lead",manualInput="deckManual",positionReadout="actualJibCar");
  parameter Rumoca.GUI.ManualAxis jibSheet(axisCommand="jib",manualInput="jibManual",positionReadout="workingJib");
  parameter Rumoca.GUI.ManualAxis forward(axisCommand="foreAft",manualInput="crewManual",positionReadout="crewX");
  parameter Rumoca.GUI.ManualAxis lateral(axisCommand="outboard",manualInput="crewManual",positionReadout="crewAcross");
  parameter Rumoca.GUI.Control deck(id="deckManual",label="Manual travelers",activeLabel="Manual travelers",bank="Deck",key="KeyM");
  parameter Rumoca.GUI.Control traveler(id="traveler",label="Main traveler",bank="Deck",gesture="ramp",key="KeyQ",negativeKey="KeyZ",neutral=.2,gain=.5);
  parameter Rumoca.GUI.Control lead(id="lead",label="Jib traveler",bank="Deck",gesture="ramp",key="KeyE",negativeKey="KeyX",neutral=.45,gain=.5,limit=.88,displayUnit="m");
  parameter Rumoca.GUI.Control haul(id="jibManual",label="Manual jib",activeLabel="Manual jib",bank="Deck",key="Digit8");
  parameter Rumoca.GUI.Control jib(id="jib",label="Jib sheet",bank="Deck",gesture="lever",key="KeyI",negativeKey="KeyK",
    lowLabel="Port",highLabel="Starboard",gain=.5);
  parameter Rumoca.GUI.Control halyard(id="halyard",label="Jib halyard",bank="Deck",gesture="ramp",key="KeyO",negativeKey="KeyL",neutral=.55,gain=.4);
  parameter Rumoca.GUI.Control assist(id="tackAssist",label="Tack assist",bank="Deck",key="KeyJ",neutral=1);
  parameter Rumoca.GUI.Control marker(id="showCrew",label="Crew marker",activeLabel="Crew marker",bank="Crew",key="Digit9",neutral=1);
  parameter Rumoca.GUI.Control move(id="crewManual",label="Manual crew",activeLabel="Manual crew",bank="Crew",key="KeyB");
  parameter Rumoca.GUI.Control hike(id="outboard",label="Port or starboard",bank="Crew",gesture="lever",key="ArrowLeft",negativeKey="ArrowRight",positiveLeft=true,gain=.8);
  parameter Rumoca.GUI.Control bow(id="foreAft",label="Forward or aft",bank="Crew",gesture="lever",key="ArrowUp",negativeKey="ArrowDown",alternate="KeyU",negativeAlternate="KeyN",lowLabel="Aft",highLabel="Forward",gain=.6,limit=.72,displayUnit="m");
  parameter Rumoca.GUI.Readout main(outputName="mainLoad",label="Mainsheet",displayUnit="N",bank="Helm");
  parameter Rumoca.GUI.Readout sweep(outputName="mainTrim",label="Boom angle",displayUnit="°",factor=57.295779513,precision=1,bank="Helm");
  parameter Rumoca.GUI.Readout appliedMain(outputName="actualMainCar",label="Traveler ease",factor=100,displayUnit="%",bank="Deck");
  parameter Rumoca.GUI.Readout appliedLead(outputName="actualJibCar",label="Jib car",factor=100,displayUnit="cm",bank="Deck");
  parameter Rumoca.GUI.Readout appliedJib(outputName="workingJib",label="Jib haul (− port)",factor=100,displayUnit="%",bank="Deck");
  parameter Rumoca.GUI.Readout crewFraction(outputName="crewAcross",label="Hike",factor=100,displayUnit="%",bank="Crew");
  parameter Rumoca.GUI.Readout jibAngle(outputName="jibTrim",label="Jib angle",displayUnit="°",factor=57.295779513,precision=1,bank="Deck");
  parameter Rumoca.GUI.Readout boomTorque(outputName="mainDrive",label="Main sheet torque",displayUnit="N·m",precision=1,bank="Deck");
  parameter Rumoca.GUI.Readout jibTorque(outputName="jibDrive",label="Jib sheet torque",displayUnit="N·m",precision=1,bank="Deck");
  parameter Rumoca.GUI.Readout port(outputName="portJib",label="Port sheet",displayUnit="N",bank="Deck");
  parameter Rumoca.GUI.Readout starboard(outputName="starboardJib",label="Starboard sheet",displayUnit="N",bank="Deck");
  parameter Rumoca.GUI.Readout x(outputName="crewX",label="Forward",precision=2,displayUnit="m",bank="Crew");
  parameter Rumoca.GUI.Readout y(outputName="crewY",label="Port",precision=2,displayUnit="m",bank="Crew");
end Controls;
