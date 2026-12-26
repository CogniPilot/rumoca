within RumPakStd.Worlds.AucklandTwistedWindTunnel;
model World "Open-jet tunnel operating point and instrumented sail pressure rig"
  extends TestSection;
  input Real yaw(unit="rad")=19*Modelica.Constants.pi/180;
  PressureRig.Plant rig(jet=jetSpeed,yaw=yaw,wire=wire);
  annotation(Documentation(info="<html><p>Use the air field to sample the twisted jet at a vehicle site. The jet spans lateral positions from -3.5 to 3.5 m and heights from 0 to 3.5 m. Outside it the air is still. Change wire settings or the fan input on the world. The pressure rig and the aircraft both sample the same drive conditions.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Cubs2.System\">Cubs2.System</a> as PlatformType.</p></html>"));
end World;
