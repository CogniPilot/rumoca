within Rumoca.Simulation;
model UniformEnvironment "Spatially uniform environment for controlled experiments"
  extends PartialEnvironment;
  parameter Real windENU[3](each unit="m/s")=zeros(3),currentENU[3](each unit="m/s")=zeros(3);
  parameter Real floorHeight(unit="m")=0,waterHeight(unit="m")=floorHeight;
equation
  for i in 1:nSites loop
    air[i,:]=windENU;
    terrain[i]=floorHeight;
    surface[i]=max(floorHeight,waterHeight);
    water[i,:]=if waterHeight>floorHeight then currentENU else zeros(3);
  end for;
end UniformEnvironment;
