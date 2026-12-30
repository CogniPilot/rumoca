within RumPakStd.Entities.PilothouseSloop;
model System "World-coupled PilothouseSloop"
  extends RumPakStd.Systems.SailingSystem(redeclare model Vessel=Plant,
    final linkCount=3,final tacks=[plant.footX[1],0,plant.footZ[1];plant.footX[2],0,plant.footZ[2]],
    final rudderAxis=[plant.foilX[2],0,plant.foilTop[2]]);
  discrete output Real bowSources[14,6](each start=0,each fixed=true)
    "Displacement sources from the immersed sections in hull axes";
equation
  when sample(0,.1) then
    bowSources=Rumoca.Marine.Environment.BowWavePatch.hullSources({surge,sway},
      Rumoca.Marine.Environment.hullSource(0,0,0,heel,plant.pitch,hullStations,hullOffset,plant.sectionVolume),
      hullStations,hullWidths);
  end when;
end System;
