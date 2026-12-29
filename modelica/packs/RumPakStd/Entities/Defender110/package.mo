within RumPakStd.Entities;
package Defender110 "Defender 110 P300 S with four wheel terrain-height inputs"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Drive a Defender 110 P300 S over uneven ground and compare the loads on
the four wheels. In <a href='modelica://RumPakStd.Entities.Defender110.Drive'>Drive</a>, set <code>drive</code> and <code>brake</code>
between 0 and 1. Steering runs from -1 for full left to 1 for full
right. A reverse request takes effect once the vehicle stops. The signed
<code>speed</code> becomes negative when backing up.</p>
<p><a href='modelica://RumPakStd.Entities.Defender110.System'>System</a> samples the terrain at the previous wheel positions every
20 ms by default. Its <code>wheelNormal</code> and <code>tireSlipRatio</code>
arrays use front-left, front-right, rear-left, rear-right order. Compare
them to distinguish wheel unloading from wheel spin. Each wheel contacts
the ground at a single height sample.</p>
<p>Run <a href='modelica://RumPakStd.Entities.Defender110.Test.LevelGroundDrive'>LevelGroundDrive</a>
to see the model accelerate, turn right, brake and reverse on level ground.</p>
</html>"));
end Defender110;
