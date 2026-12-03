within Rumoca.Systems.Powerboat.SeaRaySundancer320;
model System "World-coupled SeaRaySundancer320"
  extends Rumoca.Simulation.PartialSystem(final nSites=15);
  Plant plant(meanSeaLevel=surface[1],waterVelocityENU=water[1,:],
    sectionWaterElevation={{surface[1+(h-1)*6+j]-surface[1] for j in 1:6} for h in 1:2},
    driveWaterElevation=surface[14:15]-fill(surface[1],2));
equation
  sites[1,:]=plant.boatPose[1:3];
  for h in 1:2 loop
    for j in 1:6 loop
      sites[1+(h-1)*6+j,:]=plant.sectionPointsENU[h,j,:];
    end for;
  end for;
  sites[14:15,:]=plant.drivePointsENU;
end System;
