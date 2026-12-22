within RumPakStd.Worlds.Outdoor.Ocean.Scenarios;
model KeeperWalk "Velocity-controlled walker in the two-storey keeper's quarters"
  constant Real deck=RumPakStd.Worlds.Outdoor.Ocean.Boardwalk.origin[3],rise=2.74;
  // The survey is in ENU. Walls leave a 1.3 m front doorway and the stairwell
  // occupies the east side. The upper bed and lower tables block only their own floor.
  constant Real walls[13,7]=[
    36.175,40.66,deck+2.7,2.175,.11,2.7,0;
    41.825,40.66,deck+2.7,2.175,.11,2.7,0;
    39,45.99,deck+2.7,5,.11,2.7,0;
    34.11,43.325,deck+2.7,.11,2.775,2.7,0;
    43.89,43.325,deck+2.7,.11,2.775,2.7,0;
    40.86,43.31,deck+1.83,.04,1.76,1.83,0;
    42.14,43.31,deck+1.83,.04,1.76,1.83,0;
    36.45,45.18,deck+.46,1.34,.43,.46,0;
    36.54,43.87,deck+.25,.775,.365,.25,0;
    39.72,45.41,deck+.39,.855,.345,.39,0;
    36.44,44.4,deck+rise+.35,.915,1.14,.35,0;
    36.87,41.01,deck+.51,.70,.285,.51,0;
    39,40.66,deck+rise+1.35,.65,.11,1.35,0];
  inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=deck,nObstacles=13,obstacles=walls);
  parameter Real startXY[2]={39,41.2};
  input Real velocityENU[2](each unit="m/s")=zeros(2);
  RumPakStd.Entities.Actors.Walker keeper(appearance=appearance,startXY=startXY,id=1,velocityENU=velocityENU,supportHeight=floorHeight);
  discrete Boolean upstairs(start=false,fixed=true);
  Real floorHeight;
  input RumPakStd.Entities.Actors.Appearance appearance;
  output Integer look[12]=keeper.look;
  output RumPakStd.Entities.Actors.AnimationState animation=keeper.animation;
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=RumPakStd.Entities.Actors.linkCount);
protected
  Boolean onFlight;
equation
  connect(keeper.rendered,render.entities[1]);
  onFlight=abs(keeper.xy[1]-41.5)<.61 and keeper.xy[2]>=41.55 and keeper.xy[2]<=45.07;
  floorHeight=deck+(if onFlight then rise*(keeper.xy[2]-41.55)/3.52 elseif upstairs then rise else 0);
  when sample(keeper.tick,keeper.tick) then
    upstairs=if onFlight then keeper.xy[2]>43.31 else pre(upstairs);
  end when;
end KeeperWalk;
