within RumPakStd.Entities.BostonWhaler190;
model Cruise "Operate the helm in any world with a water field"
  extends RumPakStd.Systems.PowerboatHelm(redeclare model PlatformType = System);
end Cruise;
