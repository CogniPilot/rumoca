within RumPakStd.Entities.Microduck;
model Stand "Hold the starting posture with the electric leg servos"
  parameter Real legPositionGain(min=0)=1600 "Position control gain for standing on level ground";
  extends Entities.Microduck.Robot(
    leftHipYaw(positionGain=legPositionGain),
    leftHipRoll(positionGain=legPositionGain),
    leftHipPitch(positionGain=legPositionGain),
    leftKnee(positionGain=legPositionGain),
    leftAnkle(positionGain=legPositionGain),
    rightHipYaw(positionGain=legPositionGain),
    rightHipRoll(positionGain=legPositionGain),
    rightHipPitch(positionGain=legPositionGain),
    rightKnee(positionGain=legPositionGain),
    rightAnkle(positionGain=legPositionGain));
end Stand;
