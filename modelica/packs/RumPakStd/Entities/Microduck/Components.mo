within RumPakStd.Entities.Microduck;
package Components "Editable component defaults for the Microduck assembly"
  import MB = Rumoca.MultiBodyLie;
  model Trunk "Rigid body of the trunk, the root of the tree: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.199224*1^3,
      r_CM={-0.0226332,-2.70828e-5,0.00280064}*1,
      I_11=0.000123975*1^5,
      I_22=0.000145931*1^5,
      I_33=0.000115351*1^5,
      I_21=7.1651e-08*1^5,
      I_31=-2.06915e-05*1^5,
      I_32=1.32429e-07*1^5,
      animation=false,
      angles_fixed=true
    );
  end Trunk;
  model LeftHipYawLink "Rigid body of the left hip yaw link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0230406*1^3,
      r_CM={-8.8e-11,0.00099414,0.0168917}*1,
      I_11=4.1964e-06*1^5,
      I_22=3.41752e-06*1^5,
      I_33=2.3265e-06*1^5,
      I_21=-0.0*1^5,
      I_31=-0.0*1^5,
      I_32=-5.0881e-08*1^5,
      animation=false
    );
  end LeftHipYawLink;
  model LeftHipRollLink "Rigid body of the left hip roll link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.00618934*1^3,
      r_CM={0.014815,1.6179e-8,-0.00829992}*1,
      I_11=8.60626e-07*1^5,
      I_22=1.15753e-06*1^5,
      I_33=6.51588e-07*1^5,
      I_21=1e-12*1^5,
      I_31=3.89882e-07*1^5,
      I_32=-1e-12*1^5,
      animation=false
    );
  end LeftHipRollLink;
  model LeftUpperLeg "Rigid body of the left upper leg: mass, centre of mass and inertia"
    parameter Real length(unit = "m")=0.042190056700720374;
    final parameter Real lengthScale=length/0.042190056700720374;
    extends MB.Parts.Body(
      m=0.0482067*lengthScale^3,
      r_CM={0.006766,0.0228838,0.0134531}*lengthScale,
      I_11=1.68753e-05*lengthScale^5,
      I_22=1.03691e-05*lengthScale^5,
      I_33=1.98269e-05*lengthScale^5,
      I_21=-4.41852e-06*lengthScale^5,
      I_31=2.27982e-07*lengthScale^5,
      I_32=3.89298e-07*lengthScale^5,
      animation=false
    );
  end LeftUpperLeg;
  model LeftLowerLeg "Rigid body of the left lower leg: mass, centre of mass and inertia"
    parameter Real length(unit = "m")=0.04939635614091388;
    final parameter Real lengthScale=length/0.04939635614091388;
    extends MB.Parts.Body(
      m=0.0215844*lengthScale^3,
      r_CM={-1.52e-10,0.0318937,-0.00953505}*lengthScale,
      I_11=5.25056e-06*lengthScale^5,
      I_22=2.15507e-06*lengthScale^5,
      I_33=4.33925e-06*lengthScale^5,
      I_21=-1e-12*lengthScale^5,
      I_31=0.0*lengthScale^5,
      I_32=7.65005e-07*lengthScale^5,
      animation=false
    );
  end LeftLowerLeg;
  model LeftFoot "Rigid body of the left foot: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0300246*1^3,
      r_CM={-0.00615742,-0.0137483,-0.0156585}*1,
      I_11=5.91525e-06*1^5,
      I_22=1.11534e-05*1^5,
      I_33=7.74016e-06*1^5,
      I_21=-2.05354e-07*1^5,
      I_31=8.218e-08*1^5,
      I_32=5.6722e-08*1^5,
      animation=false
    );
  end LeftFoot;
  model NeckLink "Rigid body of the neck link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0368414*1^3,
      r_CM={-0.0,-0.025,0.0141665}*1,
      I_11=1.72925e-05*1^5,
      I_22=3.12694e-06*1^5,
      I_33=1.63707e-05*1^5,
      I_21=-0.0*1^5,
      I_31=0.0*1^5,
      I_32=-0.0*1^5,
      animation=false
    );
  end NeckLink;
  model HeadPitchLink "Rigid body of the head pitch link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.00572*1^3,
      r_CM={-6.533e-9,0.0116641,-0.0145}*1,
      I_11=1.09186e-06*1^5,
      I_22=9.66855e-07*1^5,
      I_33=5.12111e-07*1^5,
      I_21=0.0*1^5,
      I_31=0.0*1^5,
      I_32=0.0*1^5,
      animation=false
    );
  end HeadPitchLink;
  model HeadYawLink "Rigid body of the head yaw link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0486*1^3,
      r_CM={-0.000166657,-0.00500964,0.0178065}*1,
      I_11=6.97903e-06*1^5,
      I_22=8.10293e-06*1^5,
      I_33=9.57884e-06*1^5,
      I_21=3.21657e-07*1^5,
      I_31=-3.4797e-08*1^5,
      I_32=3.4295e-07*1^5,
      animation=false
    );
  end HeadYawLink;
  model Head "Rigid body of the head: mass, centre of mass and inertia"
    parameter Real jawMass(unit = "kg")=0.005;
    parameter Real jawLength(unit = "m")=0.03;
    parameter Real lumpedInertia[6](each unit = "kg.m2")={0.000320812,0.0002541,0.000149882,-6.32289e-7,6.57154e-6,4.18475e-6}
      "Imported head/jaw COM inertia: xx, yy, zz, xy, xz, yz";
    final parameter Real jawToHead[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(Rumoca.LieGroups.SO3.Quat.normalize({0.704015,-0.0,0.710185,0.0}));
    final parameter Real jawCentreInHead[3](each unit = "m")={-0.00809334,-0.0,-0.0777383}-jawToHead*{jawLength/2,0,0};
    final parameter Real jawInertia[3,3](each unit = "kg.m2")={{jawMass*(0.025^2+0.012^2)/12,0,0},{0,jawMass*(jawLength^2+0.012^2)/12,0},{0,0,jawMass*(jawLength^2+0.025^2)/12}};
    final parameter Entities.Microduck.Mechanics.MassProperties properties=Entities.Microduck.Mechanics.splitHead(0.188766,{0.00460523,0.00120047,-0.0324761},lumpedInertia,jawMass,jawCentreInHead,jawToHead,jawInertia);
    extends MB.Parts.Body(
      m=properties.m,
      r_CM=properties.c,
      I_11=properties.I[1,1],
      I_22=properties.I[2,2],
      I_33=properties.I[3,3],
      I_21=properties.I[1,2],
      I_31=properties.I[1,3],
      I_32=properties.I[2,3],
      animation=false
    );
  end Head;
  model RightHipYawLink "Rigid body of the right hip yaw link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0230406*1^3,
      r_CM={-8.8e-11,0.00099414,0.0168917}*1,
      I_11=4.1964e-06*1^5,
      I_22=3.41752e-06*1^5,
      I_33=2.3265e-06*1^5,
      I_21=-0.0*1^5,
      I_31=-0.0*1^5,
      I_32=-5.0881e-08*1^5,
      animation=false
    );
  end RightHipYawLink;
  model RightHipRollLink "Rigid body of the right hip roll link: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.00618934*1^3,
      r_CM={0.014815,1.6212e-8,-0.00829992}*1,
      I_11=8.60626e-07*1^5,
      I_22=1.15753e-06*1^5,
      I_33=6.51588e-07*1^5,
      I_21=1e-12*1^5,
      I_31=3.89882e-07*1^5,
      I_32=-1e-12*1^5,
      animation=false
    );
  end RightHipRollLink;
  model RightUpperLeg "Rigid body of the right upper leg: mass, centre of mass and inertia"
    parameter Real length(unit = "m")=0.042190056700720374;
    final parameter Real lengthScale=length/0.042190056700720374;
    extends MB.Parts.Body(
      m=0.0482067*lengthScale^3,
      r_CM={-0.006766,0.0228838,0.0134531}*lengthScale,
      I_11=1.68753e-05*lengthScale^5,
      I_22=1.03691e-05*lengthScale^5,
      I_33=1.98269e-05*lengthScale^5,
      I_21=4.41852e-06*lengthScale^5,
      I_31=-2.27982e-07*lengthScale^5,
      I_32=3.89298e-07*lengthScale^5,
      animation=false
    );
  end RightUpperLeg;
  model RightLowerLeg "Rigid body of the right lower leg: mass, centre of mass and inertia"
    parameter Real length(unit = "m")=0.04939635614091388;
    final parameter Real lengthScale=length/0.04939635614091388;
    extends MB.Parts.Body(
      m=0.0215844*lengthScale^3,
      r_CM={-0.0318937,-1.52e-10,-0.00953505}*lengthScale,
      I_11=2.15507e-06*lengthScale^5,
      I_22=5.25056e-06*lengthScale^5,
      I_33=4.33925e-06*lengthScale^5,
      I_21=1e-12*lengthScale^5,
      I_31=-7.65005e-07*lengthScale^5,
      I_32=0.0*lengthScale^5,
      animation=false
    );
  end RightLowerLeg;
  model RightFoot "Rigid body of the right foot: mass, centre of mass and inertia"
    extends MB.Parts.Body(
      m=0.0300251*1^3,
      r_CM={0.00615539,-0.0137482,-0.0156566}*1,
      I_11=5.91534e-06*1^5,
      I_22=1.11534e-05*1^5,
      I_33=7.74015e-06*1^5,
      I_21=2.04877e-07*1^5,
      I_31=-8.2467e-08*1^5,
      I_32=5.7017e-08*1^5,
      animation=false
    );
  end RightFoot;
  model LeftHipYawMount "Fixed pose of the left hip yaw frame in its parent body"
    parameter Real hipWidth(unit = "m")=0.035;
    extends MB.Parts.FixedRotation(
      r={0.006,hipWidth/2,-0.005},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.9999999999999998,0.0},
      n_y={0.9999999999999998,0.0,0.0},
      animation=false
    );
  end LeftHipYawMount;
  model LeftHipRollMount "Fixed pose of the left hip roll frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.0,0.0165,0.0125},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.9999999999999998,-0.0,0.0},
      n_y={0.0,0.0,-0.9999999999999998},
      animation=false
    );
  end LeftHipRollMount;
  model LeftHipPitchMount "Fixed pose of the left hip pitch frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.025,0.0,-0.0185},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,-1.0,0.0},
      n_y={0.0,0.0,-1.0},
      animation=false
    );
  end LeftHipPitchMount;
  model LeftKneeMount "Fixed pose of the left knee frame in its parent body"
    parameter Real upperLegLength(unit = "m")=0.042190056700720374;
    extends MB.Parts.FixedRotation(
      r={0.022,0.0357771,-0.004}*(upperLegLength/0.042190056700720374),
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.9999999999999998,0.0},
      n_y={0.9999999999999998,0.0,0.0},
      animation=false
    );
  end LeftKneeMount;
  model LeftAnkleMount "Fixed pose of the left ankle frame in its parent body"
    parameter Real lowerLegLength(unit = "m")=0.04939635614091388;
    extends MB.Parts.FixedRotation(
      r={-0.0,0.042,-0.026}*(lowerLegLength/0.04939635614091388),
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={1.0,0.0,0.0},
      n_y={0.0,-1.0,-0.0},
      animation=false
    );
  end LeftAnkleMount;
  model NeckPitchMount "Fixed pose of the neck pitch frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.026,0.0145,0.0324215},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={-0.9999999999999998,0.0,-0.0},
      n_y={0.0,0.0,-0.9999999999999998},
      animation=false
    );
  end NeckPitchMount;
  model HeadPitchMount "Fixed pose of the head pitch frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.0,-0.05,0.0},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={1.0,-0.0,0.0},
      n_y={0.0,-1.0,0.0},
      animation=false
    );
  end HeadPitchMount;
  model HeadYawMount "Fixed pose of the head yaw frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.0,0.0186931,-0.0145},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={-0.9999999999999998,0.0,0.0},
      n_y={0.0,0.0,0.9999999999999998},
      animation=false
    );
  end HeadYawMount;
  model HeadRollMount "Fixed pose of the head roll frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.0179,0.0,0.0145},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,-0.0,0.9999999999999998},
      n_y={0.0,0.9999999999999998,0.0},
      animation=false
    );
  end HeadRollMount;
  model RightHipYawMount "Fixed pose of the right hip yaw frame in its parent body"
    parameter Real hipWidth(unit = "m")=0.035;
    extends MB.Parts.FixedRotation(
      r={0.006,-hipWidth/2,-0.005},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.9999999999999998,0.0},
      n_y={0.9999999999999998,0.0,-0.0},
      animation=false
    );
  end RightHipYawMount;
  model RightHipRollMount "Fixed pose of the right hip roll frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.0,0.0165,0.0125},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={-0.9999999999999998,0.0,0.0},
      n_y={0.0,0.0,0.9999999999999998},
      animation=false
    );
  end RightHipRollMount;
  model RightHipPitchMount "Fixed pose of the right hip pitch frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.025,0.0,-0.0185},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,-1.0,0.0},
      n_y={0.0,0.0,-1.0},
      animation=false
    );
  end RightHipPitchMount;
  model RightKneeMount "Fixed pose of the right knee frame in its parent body"
    parameter Real upperLegLength(unit = "m")=0.042190056700720374;
    extends MB.Parts.FixedRotation(
      r={-0.022,0.0357771,-0.004}*(upperLegLength/0.042190056700720374),
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={1.0,-0.0,0.0},
      n_y={0.0,-1.0,0.0},
      animation=false
    );
  end RightKneeMount;
  model RightAnkleMount "Fixed pose of the right ankle frame in its parent body"
    parameter Real lowerLegLength(unit = "m")=0.04939635614091388;
    extends MB.Parts.FixedRotation(
      r={-0.042,0.0,-0.026}*(lowerLegLength/0.04939635614091388),
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.9999999999999998,0.0},
      n_y={0.9999999999999998,0.0,-0.0},
      animation=false
    );
  end RightAnkleMount;
  record ServoSupplyLoad "Supply current as an affine function of voltage at the current servo state"
    Real current(unit="A");
    Real conductance(unit="A/V");
    Real currentAtZero(unit="A");
  end ServoSupplyLoad;

  model RevoluteServo "Dynamixel XL330 position servo with identified DC motor, friction and 2-node thermal network"
    parameter Boolean positionActuator=false
      "Use the position actuator and passive joint coefficients of Pollen's browser MJCF instead of the electrical servo";
    parameter Real n[3]={0,0,1};
    parameter Real minimum(unit = "rad")=-1.5707963267948966;
    parameter Real maximum(unit = "rad")=1.5707963267948966;
    parameter Real home(unit = "rad")=0;
    parameter Real commandCentre(unit = "rad")=home;
    parameter Real armature(unit = "kg.m2")=if positionActuator then 0.0018 else 0.001573222677933975;
    parameter Real kp(unit = "N.m/rad")=0.55;
    parameter Real damping(unit = "N.m.s/rad")=if positionActuator then 0.053 else 0.005788445053875673;
    parameter Real friction(unit = "N.m")=if positionActuator then 0.0048 else 0.011919956825702578;
    parameter Real frictionSpeed(unit = "rad/s")=0.005;
    parameter Real torqueLimit(unit = "N.m")=0.96;
    parameter Real positionGain=200;
    parameter Real gainDivisor=256;
    parameter Real pwmLimit=885;
    parameter Real countsPerRevolution=4096;
    parameter Real torqueConstant(unit = "N.m/A")=0.3459739511711113;
    parameter Real resistance(unit = "Ohm")=2.501880848390462;
    parameter Real ambientTemperature(unit = "K")=293.15;
    parameter Real alphaCopper(unit = "1/K")=0.00393;
    parameter Real windingHeatCapacity(unit = "J/K")=1.0;
    parameter Real housingHeatCapacity(unit = "J/K")=12.0;
    parameter Real windingToHousingConductance(unit = "W/K")=0.15;
    parameter Real housingToAmbientConductance(unit = "W/K")=0.08;
    parameter Real stopStiffness(unit = "N.m/rad")=100;
    parameter Real stopDamping(unit = "N.m.s/rad")=0.9;
    final parameter Real errorGain=positionGain*(countsPerRevolution/(2*Modelica.Constants.pi))/(gainDivisor*pwmLimit);
    input Real action;
    input Boolean usePositionTarget=false;
    input Real positionTarget(unit = "rad")=home;
    input Real vSupply(unit = "V")=7.4;
    MB.Interfaces.Frame_a frame_a;
    MB.Interfaces.Frame_b frame_b;
    output Real phi(unit = "rad");
    output Real w(unit = "rad/s");
    output Real target(unit = "rad");
    output Real torque(unit = "N.m");
    output Real drive;
    output Real voltage(unit = "V");
    output Real windingResistance(unit = "Ohm");
    output Real motorCurrent(unit = "A");
    output Real supplyCurrent(unit = "A");
    output ServoSupplyLoad supplyLoad;
    output Real frictionTorque(unit = "N.m");
    output Real copperLoss(unit = "W");
    output Real frictionLoss(unit = "W");
    output Real windingTemperature(start=ambientTemperature,fixed=true,unit = "K");
    output Real housingTemperature(start=ambientTemperature,fixed=true,unit = "K");
    Real tauStop(unit = "N.m");
    replaceable MB.Joints.Revolute joint constrainedby MB.Joints.PartialServoJoint(n=n,useAxisFlange=true,armature=armature,phi(start=home,fixed=true),w(start=0,fixed=true));
    Entities.Microduck.Mechanics.Drive rotor;
  protected
    final parameter Boolean electricalDrive=armature>0 and not positionActuator;
  equation
    connect(frame_a,joint.frame_a);
    connect(joint.frame_b,frame_b);
    connect(rotor.flange,joint.axis);
    phi=joint.phi;
    w=joint.w;
    target=if usePositionTarget then positionTarget else max(minimum,min(maximum,commandCentre+0.5*(maximum-minimum)*max(-1,min(1,action))));
    windingResistance=resistance*(1+alphaCopper*(windingTemperature-ambientTemperature));
    // The MJCF actuator has no motor: no duty, current or copper loss.
    drive=if electricalDrive then max(-1,min(1,errorGain*(target-phi))) else 0;
    voltage=vSupply*drive;
    motorCurrent=if electricalDrive then (voltage-torqueConstant*w)/windingResistance else 0;
    supplyCurrent=drive*motorCurrent;
    supplyLoad.current=supplyCurrent;
    supplyLoad.conductance=if electricalDrive then drive^2/windingResistance else 0;
    supplyLoad.currentAtZero=if electricalDrive then -drive*torqueConstant*w/windingResistance else 0;
    frictionTorque=if armature>0 or positionActuator then friction*tanh(w/frictionSpeed)+damping*w else 0;
    copperLoss=windingResistance*motorCurrent^2;
    frictionLoss=frictionTorque*w;
    der(windingTemperature)=(copperLoss-windingToHousingConductance*(windingTemperature-housingTemperature))/windingHeatCapacity;
    der(housingTemperature)=(frictionLoss+windingToHousingConductance*(windingTemperature-housingTemperature)-housingToAmbientConductance*(housingTemperature-ambientTemperature))/housingHeatCapacity;
    // The MJCF actuator is the articulated plant's law, so the two plants share one definition.
    torque=if positionActuator then Entities.Microduck.ArticulatedMechanics.positionActuatorTorque(
      target,phi,w,kp,torqueLimit,friction,frictionSpeed,damping) else torqueConstant*motorCurrent-frictionTorque;
    tauStop=if armature<=0 then 0 else if phi>maximum then -max(0,stopStiffness*(phi-maximum)+stopDamping*w) else if phi<minimum then max(0,stopStiffness*(minimum-phi)-stopDamping*w) else 0;
    rotor.command=torque+tauStop;
  end RevoluteServo;
  function batteryOcvRatio "29-point nonlinear Li-ion OCV/OCVmax vs SOC from MSL TransientData.ExampleData"
    input Real soc;
    output Real ratio;
  protected
    constant Real socGrid[29]={0.00,0.01,0.02,0.03,0.04,0.05,0.06,0.07,0.08,0.09,0.10,0.15,0.20,0.25,0.30,0.35,0.40,0.45,0.50,0.55,0.60,0.65,0.70,0.75,0.80,0.85,0.90,0.95,1.00};
    constant Real ocvGrid[29]={0.595,0.656,0.688,0.714,0.737,0.744,0.750,0.754,0.756,0.758,0.761,0.774,0.786,0.795,0.804,0.811,0.818,0.826,0.835,0.843,0.855,0.871,0.888,0.905,0.926,0.943,0.964,0.980,1.000};
    Real s;
    Real alpha;
  algorithm
    s := max(0.0,min(1.0,soc));
    ratio := ocvGrid[29];
    for k in 1:28 loop
      if s>=socGrid[k] and s<=socGrid[k+1] then
        alpha := (s-socGrid[k])/(socGrid[k+1]-socGrid[k]);
        ratio := ocvGrid[k]+alpha*(ocvGrid[k+1]-ocvGrid[k]);
      end if;
    end for;
  end batteryOcvRatio;
  model Battery2S "Two-cell NP-F550 lithium-ion pack with nonlinear OCV(SOC) and two RC polarization branches"
    parameter Real soc0=0.68;
    parameter Real cellCapacity(unit = "A.s")=9360;
    parameter Real cellResistance(unit = "Ohm")=0.05;
    parameter Integer Ns=2;
    parameter Real ocvMaxCell(unit = "V")=4.2;
    final parameter Real r0(unit = "Ohm")=Ns*0.7*cellResistance;
    final parameter Real r1(unit = "Ohm")=Ns*0.2*cellResistance;
    final parameter Real r2(unit = "Ohm")=Ns*0.1*cellResistance;
    final parameter Real tau1(unit = "s")=60.0;
    final parameter Real tau2(unit = "s")=10.0;
    parameter Boolean affineLoad=false "The load obeys iLoad = loadConductance*vTerminal + loadCurrentAtZero"
      annotation(Evaluate=true);
    input Real iLoad(unit = "A");
    input Real loadConductance(unit = "A/V")=0;
    input Real loadCurrentAtZero(unit = "A")=0;
    output Real soc(start=soc0,fixed=true);
    output Real vOC(unit = "V");
    output Real vTerminal(unit = "V");
    Real vRC1(start=0,fixed=true,unit = "V");
    Real vRC2(start=0,fixed=true,unit = "V");
  protected
    Real voltageBeforeLoad(unit="V");
  equation
    der(soc)=-iLoad/cellCapacity;
    der(vRC1)=(r1*iLoad-vRC1)/tau1;
    der(vRC2)=(r2*iLoad-vRC2)/tau2;
    vOC=Ns*ocvMaxCell*batteryOcvRatio(soc);
    voltageBeforeLoad=vOC-vRC1-vRC2;
    if affineLoad then
      assert(1+r0*loadConductance>0,"The load and battery must define a unique terminal voltage");
      vTerminal=max(0.0,(voltageBeforeLoad-r0*loadCurrentAtZero)/(1+r0*loadConductance));
    else
      vTerminal=max(0.0,vOC-r0*iLoad-vRC1-vRC2);
    end if;
  end Battery2S;
  model LeftHipYawServo "Servo of the left hip yaw joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-0.4363323129985824,
      maximum=0.5235987755982988,
      home=0
    );
  end LeftHipYawServo;
  model LeftHipRollServo "Servo of the left hip roll joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-0.3839724354386992,
      maximum=0.38397243543880577,
      home=-0.0873
    );
  end LeftHipRollServo;
  model LeftHipPitchServo "Servo of the left hip pitch joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.570796326794949,
      maximum=1.5707963267948442,
      home=-0.4579
    );
  end LeftHipPitchServo;
  model LeftKneeServo "Servo of the left knee joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267948983,
      maximum=1.5707963267948948,
      home=-0.0049
    );
  end LeftKneeServo;
  model LeftAnkleServo "Servo of the left ankle joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267949063,
      maximum=1.5707963267948868,
      home=0.453
    );
  end LeftAnkleServo;
  model NeckPitchServo "Servo of the neck pitch joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267948974,
      maximum=1.0471975511965967,
      home=0.3491
    );
  end NeckPitchServo;
  model HeadPitchServo "Servo of the head pitch joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267948966,
      maximum=1.5707963267948966,
      home=0.3491
    );
  end HeadPitchServo;
  model HeadYawServo "Servo of the head yaw joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-2.9670597283903613,
      maximum=2.9670597283903595,
      home=0
    );
  end HeadYawServo;
  model HeadRollServo "Servo of the head roll joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-0.43633231299858327,
      maximum=0.4363323129985815,
      home=0
    );
  end HeadRollServo;
  model RightHipYawServo "Servo of the right hip yaw joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-0.523598775598297,
      maximum=0.43633231299858416,
      home=0
    );
  end RightHipYawServo;
  model RightHipRollServo "Servo of the right hip roll joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-0.3839724354387507,
      maximum=0.38397243543875426,
      home=0.0873
    );
  end RightHipRollServo;
  model RightHipPitchServo "Servo of the right hip pitch joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.57079632679494,
      maximum=1.570796326794853,
      home=0.4579
    );
  end RightHipPitchServo;
  model RightKneeServo "Servo of the right knee joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267949339,
      maximum=1.5707963267948593,
      home=0.0049
    );
  end RightKneeServo;
  model RightAnkleServo "Servo of the right ankle joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0.0,0.0,1.0},
      minimum=-1.5707963267949028,
      maximum=1.5707963267948903,
      home=-0.453
    );
  end RightAnkleServo;
  model JawServo "Servo of the jaw joint: axis, angle limits and home angle"
    extends RevoluteServo(
      n={0,1,0},
      minimum=0,
      maximum=0.6108652381980153,
      home=0,
      commandCentre=0.30543261909900765,
      friction=0
    );
  end JawServo;
  model Jaw "Rigid body of the jaw as a uniform box of the given length"
    parameter Real length(unit = "m")=0.03;
    extends MB.Parts.Body(m=0.005,r_CM={length/2,0,0},I_11=m*(0.025^2+0.012^2)/12,
      I_22=m*(length^2+0.012^2)/12,I_33=m*(length^2+0.025^2)/12,animation=false);
  end Jaw;
  model TrunkImuMount "Fixed pose of the trunk IMU frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.021,6.64098e-5,-0.0146984},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={1.0,0.0,0.0},
      n_y={0.0,1.0,0.0},
      animation=false
    );
  end TrunkImuMount;
  model LeftSoleMount "Fixed pose of the left sole frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={-0.0,-0.0238146,-0.0140852},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={-0.9999999999999998,0.0,0.0},
      n_y={0.0,0.0,0.9999999999999998},
      animation=false
    );
  end LeftSoleMount;
  model CameraMount "Fixed pose of the camera frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.0155,-9.13778e-5,-0.0733},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.0,-0.9999999999999998},
      n_y={-0.0,0.9999999999999998,0.0},
      animation=false
    );
  end CameraMount;
  model TofMount "Fixed pose of the time-of-flight sensor frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.0135,0.0224086,-0.0733},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.0,0.0,-0.9999999999999998},
      n_y={-0.0,0.9999999999999998,0.0},
      animation=false
    );
  end TofMount;
  model HeadImuMount "Fixed pose of the head IMU frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.0152323,0.000111069,-0.05106},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={1.0,0.0,0.0},
      n_y={-0.0,1.0,0.0},
      animation=false
    );
  end HeadImuMount;
  model JawMount "Fixed pose of the jaw frame in its parent body"
    parameter Real jawLength(unit = "m")=0.03;
    final parameter Real childToHead[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(Rumoca.LieGroups.SO3.Quat.normalize({0.704015,-0.0,0.710185,0.0}));
    extends MB.Parts.FixedRotation(
      r={-0.00809334,-0.0,-0.0777383}-childToHead*{jawLength,0,0},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={-0.00872561527001331,0.0,-0.9999619310944591},
      n_y={-0.0,1.0,0.0},
      animation=false
    );
  end JawMount;
  model RightSoleMount "Fixed pose of the right sole frame in its parent body"
    extends MB.Parts.FixedRotation(
      r={0.0,-0.0238146,-0.0140852},
      rotationType=MB.Types.RotationTypes.TwoAxesVectors,
      n_x={0.9999999999999998,0.0,0.0},
      n_y={0.0,0.0,-0.9999999999999998},
      animation=false
    );
  end RightSoleMount;
  model SoleContact "Four ground-contact spheres at the corners of a rectangular sole"
    parameter Real footLength(unit = "m")=0.07;
    parameter Real footWidth(unit = "m")=0.04;
    extends Rumoca.MultiBodyLie.Contact.GroundContactBody(n=4,
      centre={{-footLength/2,-footWidth/2,0},{-footLength/2,footWidth/2,0},{footLength/2,-footWidth/2,0},{footLength/2,footWidth/2,0}},
      radius=fill(0.003,4),k=10000,mu=0.8);
  end SoleContact;
  model BodyContact "Configurable contact spheres attached to one robot link"
    parameter Real point[3](each unit = "m")=zeros(3);
    parameter Real radiusValue(unit = "m")=0.012;
    parameter Real sphereCentres[:,3](each unit = "m")={point};
    parameter Real sphereRadii[size(sphereCentres,1)](each unit = "m")=fill(radiusValue,size(sphereCentres,1));
    extends Rumoca.MultiBodyLie.Contact.GroundContactBody(
      n=size(sphereCentres,1),
      centre=sphereCentres,
      radius=sphereRadii,
      k=10000,
      mu=0.8
    );
  end BodyContact;
  annotation(Documentation(info="<html>
<p>Start with <code>Trunk</code> for the root body and follow each hip link into its leg. Link
dimensions use metres. A mass or centre change belongs to the affected link, so check both
sides when testing a symmetric assembly.</p>
</html>"));
end Components;
