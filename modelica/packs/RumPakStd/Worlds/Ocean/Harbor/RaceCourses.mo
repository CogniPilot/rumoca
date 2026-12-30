// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
model RaceCourses "Fleet-course chart, steward messages and the sampled competitor frame"
  parameter Integer buoyCapacity=8, legCapacity=32;
  parameter Real defaultLanes[5](each unit="m")={0,-13,13,-26,26};
  parameter String hostError="The host sets the course.";
  parameter String defaultDesignation="X1";
  parameter String pin="start pin", committee="committee boat", mark="mark ";
  parameter String triangle[3]={"Start between the pin and committee boat.",
    "Round mark 1 and then mark 2, leaving both to port.","Finish between the committee boat and pin."};
  parameter String roundLabel="Round ", leaveLabel=", leaving it to ";
  parameter String gateLabel="Pass through the gate ", finishLabel="Cross the finish line ";
  parameter String portLabel=" to port and ", starboardLabel=" to starboard.";
  parameter String gateError="A gate needs two different marks at least 2 m apart.";
  parameter String coordinateError="Enter east/north coordinates for the pin, committee boat and up to seven more buoys.";
  parameter String routeError="Enter 1 to 32 roundings or gates followed by a finish line.";
  parameter String nameError="Enter a valid course designation, such as L1 or OR2.";
  parameter String entryError="Use [index, \"port\"] or [index, \"starboard\"] for a rounding and two indices for a gate.";
  parameter String sideError="A rounding needs a mark and a side.";
  parameter String finishError="The last sequence entry must contain the two finish-line coordinate indices.";
  parameter String rules[5,2]={{"10","Port tack must keep clear"},{"11","Windward boat must keep clear"},
    {"12","Clear astern must keep clear"},{"13","Keep clear while tacking"},{"16","Allow room when changing course"}};
  parameter String touched="Touched ", turnClear="Get clear before turning", turnTarget="° / 360°";
  parameter String defaultCourse="windwardLeeward";
  parameter String examples[3,2]={{"windwardLeeward","L2"},{"olympic","X2"},{"outerTrapezoid","OR2"}};
  parameter String rounding[2,2]={{"-1","port"},{"-2","starboard"}}
    "Negative second entries specify the rounding side. Other pairs identify gates";
  parameter Real windwardLeewardCoordinates[5,2]={{22,-6.5},{-42,-6.5},{-10,-206.5},{-29,53.5},{9,53.5}};
  parameter Integer windwardLeewardSequence[4,2]={{2,-1},{3,4},{2,-1},{1,0}};
  parameter Real olympicCoordinates[5,2]={{22,-6.5},{-42,-6.5},{-10,-206.5},{163.2,-106.5},{-22,53.5}};
  parameter Integer olympicSequence[5,2]={{2,-1},{3,-1},{4,-1},{2,-1},{1,0}};
  parameter Real outerTrapezoidCoordinates[8,2]={{22,-6.5},{-42,-6.5},{-10,-206.5},{123,-165},{105,15},{141,15},{51,-4},{37,-28}};
  parameter Integer outerTrapezoidSequence[6,2]={{2,-1},{3,-1},{4,5},{3,-1},{4,-1},{7,6}};

  parameter Integer frameSize=523, poseSize=20 "Prefix required for camera and hull tracking";
  parameter Integer velocity[3]={5,6,7}, yaw=16 "Zero-based channels in the committed packet";
  parameter Integer state[2]={14,221}, rig[3,2]={{221,245},{245,248},{248,254}};
  parameter Integer cloth[2,2]={{254,374},{374,446}}, ballast[2]={446,449};
  parameter Integer main[2]={449,451}, jib[2]={451,454}, sag[2]={454,460}, tails[2]={460,496}, stay[2]={496,523};
  parameter String controls[9]={"ballastX","ballastY","ballastZ","mainCar","jibCar","exposedSheetSag","shroudTail","sailTail","stayPath"};
end RaceCourses;
