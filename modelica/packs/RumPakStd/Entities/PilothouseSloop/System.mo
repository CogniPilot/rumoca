within RumPakStd.Entities.PilothouseSloop;
model System "World-coupled PilothouseSloop"
  extends RumPakStd.Systems.SailingSystem(redeclare model Vessel=Plant);
end System;
