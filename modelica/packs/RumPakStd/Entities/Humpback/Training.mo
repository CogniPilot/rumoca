// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
package Training "Open-water cruise policy shared by rollouts and live animals"
  model Settings "Policy checkpoint, FMU ports and replay channels"
    parameter String applicationHint="Active while you pilot the whale in ordinary cruise as the wildlife host.";
    parameter String summary="Track cruise, turn, pitch and bank commands with five independent fin, fluke and sculling controls.";
    parameter String plant="HarborTrafficOpenWater";
    parameter Integer ticksPerDecision=28;
    parameter String featureNames[13]={"Bias","Speed command","Turn command","Pitch command","Bank command",
      "Forward speed","Yaw rate","Pitch","Bank","Pitch rate","Roll rate","Stroke sine","Stroke cosine"};
    parameter String actionNames[5]={"Port fin","Starboard fin","Peduncle","Fluke feather","Lateral scull"};
    parameter String stateOutput="swimmerState", powerOutput="tailPower";
    parameter String currentInput="currentVelocity";
    parameter String pilotInput="whalePilot", turnInput="whaleTurn", bankInput="whaleBank";
    parameter String directInput="whaleDirect", actionInput="whaleActuators";
    parameter Real pilot[4]={1,0,.4,-1};
    parameter String pilotFields[4]={"manual","pitchInput","effort","breach"};
    parameter String draws[9]={"yawDraw","speedDraw","turnDraw","pitchDraw","rollDraw",
      "surgeDraw","phaseDraw","eastDraw","northDraw"};
    parameter String stateFields[18]={"east","north","up","forward","vertical","elevation","pitchRate",
      "tail","tailRate","yaw","yawRate","bank","rollRate","oscillator","lateral","feather","port","starboard"};
    parameter String poseFields[6]={"east","north","up","yaw","elevation","bank"};
    parameter String rigFields[4]={"flex","feather","port","starboard"};
    parameter Integer rigChannels[4]={7,15,16,17} "Zero-based slots in a neutral playback state";
    parameter Integer underwater=1;
  end Settings;

  model Target "Pilot effort to cruise speed in metres per second"
    input Real effort,turnInput,pitchInput,bankInput;
    output Real speed,turn,pitch,roll;
  equation
    speed=1+2.5*effort;
    turn=turnInput;
    pitch=pitchInput;
    roll=bankInput;
  end Target;

  model Start "Uniform draws in checkpoint order, including both current components"
    input Real yawDraw,speedDraw,turnDraw,pitchDraw,rollDraw,surgeDraw,phaseDraw,eastDraw,northDraw;
    output Real speed,turn,pitch,roll,currentE,currentN;
    output Real east,north,up,forward,vertical,elevation,pitchRate,tail,tailRate;
    output Real yaw,yawRate,bank,rollRate,oscillator,lateral,feather,port,starboard;
  protected
    Target request(effort=speedDraw,turnInput=2*turnDraw-1,pitchInput=.35*(2*pitchDraw-1),
      bankInput=.45*(2*rollDraw-1));
  equation
    speed=request.speed;
    turn=request.turn;
    pitch=request.pitch;
    roll=request.roll;
    currentE=.3*(2*eastDraw-1);
    currentN=.3*(2*northDraw-1);
    east=-900;
    north=-200;
    up=-10;
    forward=1.5+.8*surgeDraw;
    yaw=3.141592653589793*(2*yawDraw-1);
    oscillator=6.28*phaseDraw;
    vertical=0;
    elevation=0;
    pitchRate=0;
    tail=0;
    tailRate=0;
    yawRate=0;
    bank=0;
    rollRate=0;
    lateral=0;
    feather=0;
    port=0;
    starboard=0;
  end Start;

  model Tracking "Direct drive holds the plant oscillator at its initial offset"
    input Real oscillator,clockSeconds,elevation,tail;
    output Real phase,flex;
  equation
    phase=oscillator+2.4*clockSeconds;
    flex=tail-elevation;
  end Tracking;

  model Observation
    extends RumPakStd.Training.SwimObservation;
  end Observation;

  model Score
    extends RumPakStd.Training.SwimScore(turnGain=.3,effortGain=.03,referencePower=420000);
  end Score;
  annotation(Documentation(info="<html>
<p><code>Settings</code> lists the 13 feature names in policy order and defaults to 28 ticks
per decision. For replay, match that cadence and the input ordering before comparing cruise
speeds.</p>
</html>"));
end Training;
