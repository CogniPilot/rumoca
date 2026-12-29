within RumPakStd.Entities.Hobie16;
model Plant "Automated full-size Hobie 16 with a 60 kg two-axis ballast carriage"
  extends Rumoca.Marine.Sailing.Sailboat(final catamaran=true,final hobie16=true,mass=205,ballastMass=60,
    halfSpacing=hullOffset,stationX=keelStations,
    beamHalf=hullWidths,deckZ=.23,centerMassX=-.28,
    yawInertia=315,rollInertia=520,pitchInertia=625,
    foilX={.15,-2.42,.15,-2.42},foilY={1.02,1.02,-1.02,-1.02},
    foilArea={.62,.11,.62,.11},aspect={.65,3.4,.65,3.4});
  discrete output Real bowSources[14,6](each start=0,each fixed=true);
  discrete output Real bowProfile[4,25,4](each start=0,each fixed=true);
  output Real panelPressure[42]=cat(1,mainSail.panelPressureJump,jibSail.panelPressureJump);
  output Real tapeSite[12,6]=cat(1,mainSail.tapeSite,jibSail.tapeSite);
  output Real rigGravity[2,3]={mainSail.gravity,jibSail.gravity};
  output Real rigAir[2,3]={conditions[i].air for i in 1:2};
protected
  Real hullStrips[12,3];
equation
  hullStrips=Rumoca.Marine.Environment.hullSource(0,0,0,heel,pitch,stationX,halfSpacing,sectionVolume);
  when sample(0,.1) then
    (bowSources,bowProfile)=BowWave({surge,sway},hullStrips,stationX,beamHalf,awy);
  end when;
end Plant;
