within RumPakStd;
package Worlds "Composed simulation environments"
  extends Modelica.Icons.Package;
  annotation(__rumoca(ECS="worlds"), Documentation(info="<html>
<p>Start with a world and one entity adapter. Compile this model to inspect the fields and the entity pose without a viewer.</p>
<pre>
model Placement
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model Environment = RumPakStd.Worlds.Empty.World,
    redeclare model PlatformType = RumPakStd.Entities.Defender110.System);
end Placement;
</pre>
<p>Each World class lists an example PlatformType. Change the pair together. The scenario supplies the inner world. The adapter reads fields through its outer world at sites in east, north, up metres. A dry world can omit water. Check the fields required by the adapter before pairing them.</p>
<p>For an interactive example open <a href=\"modelica://RumPakStd.Worlds.Empty.DefenderDrive\">Empty.DefenderDrive</a>. Follow its command inputs into the plant and its rendered connector into the Render system. Assign distinct IDs to multiple bodies and connect one slot per body. Use the plant's link capacity when declaring the slot.</p>
</html>"));
end Worlds;
