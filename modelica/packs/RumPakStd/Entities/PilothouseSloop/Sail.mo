within RumPakStd.Entities.PilothouseSloop;
model Sail "Pilothouse sloop under manual helm"
  extends RumPakStd.Systems.SailingHelm(redeclare model PlatformType=System);
end Sail;
