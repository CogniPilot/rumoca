within Rumoca.Worlds.Farm;
model World "Indiana farm on the McAllister survey with four crop fields and a county road"
  extends Rumoca.Simulation.PartialEnvironment;
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
equation
  for i in 1:nSites loop
    terrain[i]=Rumoca.Worlds.McAllisterPark.surveyHeight(sites[i,1],sites[i,2]);
    surface[i]=terrain[i];
    air[i,:]=windENU;
    water[i,:]=zeros(3);
  end for;
  annotation(Documentation(info="<html><p>This dry agricultural scene shares the McAllister Park ENU datum and bare-earth survey. Buildings, trees and crops are scenery. The terrain output gives ground elevation.</p></html>"));
end World;
