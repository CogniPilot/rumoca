within RumPakStd.Entities.F16;
package Rig "F-16 exterior and cockpit link order and hinge geometry"
  constant Integer linkCount=24;
  constant Real parkedHeight(unit="m")=2.04 "Initial centre of gravity above the wheel contact plane";
  constant Integer firstWheelLink=20;
  constant Integer airframeProbeCount=29;
  constant Integer attitudeLink=17;
  constant Real airspeedLimit(unit="m/s")=800*1852/3600;
  constant Real altitudeLimit(unit="m")=50000*metresPerFoot;
  constant Real hudProjection=1.00/0.35 "Combiner angular scale, vertically on the glass";
  constant Real hudProjectionX=1.00/0.47 "Combiner angular scale, horizontally on the glass";
  constant Real pivots[linkCount,3]=[
    -0.53, 1.41, 0.175;
    -0.53,-1.41, 0.175;
    -2.88, 1.15, 0.18;
    -2.88,-1.15, 0.18;
    -5.36, 0.82, 0.14;
    -5.36,-0.82, 0.14;
    -5.39, 0.00, 0.75;
     2.68, 0.00,-0.94;
    -0.35, 0.72,-0.68;
    -0.35,-0.72,-0.68;
     2.92, 0.28,-1.16;
    -1.74, 1.16,-0.65;
    -1.74,-1.16,-0.65;
     0.90, 0.00, 0.76;
    3.10, 0.34, 0.57;
    3.10,-0.34, 0.57;
    3.115,0.00, 0.72;
    3.10, 0.00, 0.50;
    3.10,-0.19, 0.59;
    2.71, 0.00,-1.93;
   -0.87, 1.12,-1.87;
   -0.87,-1.12,-1.87;
    -5.94, 0.00, 0.07;
    -5.94, 0.00,-0.07] "Hinge centres in body forward-left-up metres";
  constant Real wheelRadii[3]={0.24,0.30,0.30};
  constant Real foldAngles[3]={1.989,2.439,2.439} "Nose aft and mains forward into the wheel wells";
  constant Real axes[linkCount,3]=[
    -0.82,1,-0.022;
     0.82,1, 0.022;
    -0.17,1,-0.022;
     0.17,1, 0.022;
     0,1,0;
     0,1,0;
    -0.409,0,0.912;
     0,1,0;
    -0.197896,-0.952,-0.233524;
     0.197896,-0.952,0.233524;
     1,0,0;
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
    0,1,0;
    0,-1,0] "Local hinge axes, normalized before applying rotation";
  constant String linkNames[linkCount]={"LeadingEdgeLeft","LeadingEdgeRight",
    "FlaperonLeft","FlaperonRight","StabilatorLeft","StabilatorRight",
    "Rudder","NoseGear","MainGearLeft","MainGearRight",
    "NoseGearDoor","MainGearDoorLeft","MainGearDoorRight","Canopy",
    "AirspeedNeedle","AltitudeNeedle","AttitudeSphere","HeadingRose","PowerNeedle",
    "NoseWheel","MainWheelLeft","MainWheelRight","SpeedBrakeUpper","SpeedBrakeLower"};
end Rig;
