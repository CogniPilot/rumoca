within RumPakStd.Entities.BostonWhaler190;
model Cruise "Operate the helm in any world with a water field"
  extends RumPakStd.Systems.PowerboatHelm(redeclare model PlatformType = System,
    system(plant(bilgePump=bilgePump)));
  input Real bilgePump(min=0,max=1)=0;
end Cruise;
