within Rumoca.Systems.Powerboat.BostonWhaler190;
model System "World-coupled BostonWhaler190"
  extends Rumoca.Simulation.PartialSystem(final nSites=6);
  Plant plant(waterVelocityENU=water[1,:],stationSeaElevation=surface[2:5],propellerSeaElevation=surface[6],
    externalWrench=zeros(6),throttleLever=0,helmLever=0,bilgePump=0);
equation
  sites[1,:]=plant.boatPose[1:3];
  for k in 1:4 loop
    sites[k+1,:]={plant.stationSamplePointsENU[k,1],plant.stationSamplePointsENU[k,2],plant.boatPose[3]};
  end for;
  sites[6,:]=plant.propellerPositionENU;
end System;
