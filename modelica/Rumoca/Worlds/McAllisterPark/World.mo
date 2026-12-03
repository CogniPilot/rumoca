within Rumoca.Worlds.McAllisterPark;
model World "McAllister Park terrain and the Wabash River"
  extends Rumoca.Simulation.PartialEnvironment;
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
  parameter Real currentENU[3](each unit="m/s")=zeros(3) "Prescribed river current";
protected
  Real bankDistance[nSites](each unit="m") "Positive inside the mapped channel";
  Real level[nSites](each unit="m");
  Real ground[nSites](each unit="m");
  Real bedWeight[nSites], depthWeight[nSites];
equation
  for i in 1:nSites loop
    ground[i]=surveyHeight(sites[i,1],sites[i,2]);
    (bankDistance[i],level[i])=riverSection(sites[i,1],sites[i,2]);
    bedWeight[i]=min(1,max(0,(bankDistance[i]+6)/3.5));
    depthWeight[i]=min(1,max(0,bankDistance[i]/23));
    terrain[i]=ground[i]+bedWeight[i]^2*(3-2*bedWeight[i])*
      min(0,level[i]-0.10-3.45*depthWeight[i]^2*(3-2*depthWeight[i])-ground[i]);
    surface[i]=if bankDistance[i]>=0 then max(terrain[i],level[i]) else terrain[i];
    water[i,:]=if bankDistance[i]>=0 and sites[i,3]>=terrain[i] and sites[i,3]<=surface[i]
      then currentENU else zeros(3);
    air[i,:]=windENU;
  end for;
  annotation(Documentation(info="<html><p>ENU coordinates in metres. The 5 m USGS 3DEP survey is clamped at its boundary. Wabash water levels follow the smoothed DEM channel centre. The submerged bed is illustrative. Set currentENU and windENU for the experiment.</p></html>"));
end World;
