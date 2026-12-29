within RumPakStd.Entities.PilothouseSloop;
model System "World-coupled PilothouseSloop"
  extends RumPakStd.Systems.SailingSystem(redeclare model Vessel=Plant,
    final linkCount=3,final tacks=[plant.footX[1],0,plant.footZ[1];plant.footX[2],0,plant.footZ[2]],
    final rudderAxis=[plant.foilX[2],0,plant.foilTop[2]]);
end System;
