within RumPakStd.Entities.BostonWhaler190;
model Cruise "Operate the helm in any world with a water field"
  extends RumPakStd.Systems.PowerboatHelm(redeclare model PlatformType = System);
  annotation(Documentation(info="<html>
<p>This example binds the boat system to the shared
<a href=\"modelica://RumPakStd.Systems.PowerboatHelm\">PowerboatHelm</a>. Supply a world with
a water field. The inherited controls expose throttle and a helm positive to port.</p>
</html>"));
end Cruise;
