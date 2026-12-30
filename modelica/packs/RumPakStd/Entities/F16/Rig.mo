within RumPakStd.Entities.F16;
package Rig "F-16 exterior and cockpit link order and hinge geometry"
  constant Integer linkCount=38;
  constant Real parkedHeight(unit="m")=2.04 "Initial centre of gravity above the wheel contact plane";
  constant Integer firstWheelLink=20;
  constant Integer firstBrace=31 "Three fixed clevises, then three moving rod ends";
  constant Integer incidenceLink=37;
  constant Integer climbLink=38;
  constant Real pointerTravel(unit="m")=0.0441 "Half-height of each vertical instrument scale";
  constant Integer airframeProbeCount=29;
  constant Integer attitudeLink=17;
  constant Real airspeedLimit(unit="m/s")=800*1852/3600;
  constant Real altitudeLimit(unit="m")=50000*metresPerFoot;
  constant Real arcadePort[3](each unit="m")={1.46,.986,.421}
    "Game attachment, forward, left and up from the aircraft origin";
  constant Real hudProjection=1.00/0.35 "Combiner angular scale, vertically on the glass";
  constant Real hudProjectionX=1.00/0.47 "Combiner angular scale, horizontally on the glass";
  constant Real pivots[linkCount,3]=[
    -0.53, 1.41, 0.175;
    -0.53,-1.41, 0.175;
    -2.88, 1.15, 0.18;
    -2.88,-1.15, 0.18;
    -5.36, 1.125, 0.064;
    -5.36,-1.125, 0.064;
    -6.09, 0.00, 0.75;
     3.04, 0.00,-0.88;
    -0.35, 0.72,-0.68;
    -0.35,-0.72,-0.68;
     3.29,-0.325,-1.14;
    -0.53, 1.065,-0.85;
    -0.53,-1.065,-0.85;
     1.36, 0, 0.693;
     3.5848, 0.0693, 0.8014;
     3.5848, -0.0693, 0.8014;
     3.6118, 0, 0.6232;
     3.5785, 0, 0.5116;
     3.6046, -0.4203, 0.7897;
    3.14, 0.00,-1.9414;
   -0.86, 1.18,-1.817575;
   -0.86,-1.18,-1.817575;
    -5.94, 1.117, 0.103;
    -5.94, 1.117, 0.009;
     3.106, -0.3771, 0.6196;
     2.854, 0.3825, 0.6196;
   -5.61,0.000,-0.110;
    1.525,0.000,-0.409;
    -5.94,-1.117, 0.103;
    -5.94,-1.117, 0.009;
     1.905,0.278,-0.822;
    -0.320,0.379,-0.387;
    -0.320,-0.379,-0.387;
     3.106,0.158,-1.309;
    -0.717,0.876,-1.546;
    -0.717,-0.876,-1.546;
     3.5488, 0.0999, 0.652;
     3.5488,-0.0999, 0.652] "Hinge centres in body forward-left-up metres";
  constant Real wheelRadii[3](each unit="m")={0.2286,0.352425,0.352425}
    "Nominal 18 and 27.75 inch tire diameters";
  constant Real wheelWidths[3](each unit="m")={0.14478,0.22225,0.22225};
  constant Real strutTravel[3](each unit="m")={0.19,0.21,0.21};
  constant Real attitudeTilt(unit="rad")=0.498 "Tilt of the recessed attitude instrument towards the seat";
  constant Real tailMix=0.35 "Visual differential tail travel per unit lateral actuator travel";
  constant Real nozzleStop(unit="rad")=0.338 "Rotation of each exhaust petal at full opening";
  constant Real canopyStop(unit="rad")=0.65 "Open angle of the moving hood";
  constant Real foldAngles[3]={1.67,2.262,2.262} "Nose aft and mains forward into the wheel wells";
  constant Real doorAngles[3](each unit="rad")={1.78,1.68,1.68}
    "Open stops for the side-hinged nose and main wheel well doors";
  constant Real axes[linkCount,3]=[
    -0.82,1,-0.022;
     0.82,1, 0.022;
    -0.17,1,-0.022;
     0.17,1, 0.022;
     0,1,-0.247;
     0,1, 0.247;
    -0.409,0,0.912;
     0,1,0;
    -0.339,-0.982, 0.093;
     0.339,-0.982,-0.093;
    -1,0,0;
     1,0,0;
    -1,0,0;
     0,1,0;
     1,0,0;
     1,0,0;
     1,0,0;
     1,0,0;
     1,0,0;
     0,0,1;
     0,0,1;
     0,0,-1;
    0,1,-0.247;
    0,-1,0.247;
    0,1,0;
    0,1,0;
    1,0,0;
    1,0,0;
    0,1,0.247;
    0,-1,-0.247;
    1,0,0;1,0,0;1,0,0;1,0,0;1,0,0;1,0,0;
    0,0,1;0,0,1] "Local hinge axes, normalized before applying rotation";
  constant String linkNames[linkCount]={"LeadingEdgeLeft","LeadingEdgeRight",
    "FlaperonLeft","FlaperonRight","StabilatorLeft","StabilatorRight",
    "Rudder","NoseGear","MainGearLeft","MainGearRight",
    "NoseGearDoor","MainGearDoorLeft","MainGearDoorRight","Canopy",
    "AirspeedNeedle","AltitudeNeedle","AttitudeSphere","HeadingRose","PowerNeedle",
    "NoseWheel","MainWheelLeft","MainWheelRight","SpeedBrakeUpper","SpeedBrakeLower","Sidestick","ThrottleLever","Turbine","Fan",
    "SpeedBrakeUpperRight", "SpeedBrakeLowerRight",
    "NoseBrace", "MainBraceLeft", "MainBraceRight", "NoseRam", "MainRamLeft", "MainRamRight",
    "IncidencePointer", "ClimbPointer"};
end Rig;
