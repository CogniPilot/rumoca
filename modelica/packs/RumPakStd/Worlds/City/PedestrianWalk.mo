within RumPakStd.Worlds.City;
model PedestrianWalk "Velocity-controlled pedestrian on the city sidewalks"
  inner World world;
  input RumPakStd.Entities.Pedestrian.Appearance appearance;
  input Real spawnOffset[2]=zeros(2);
  input Real nearby[4,8]=zeros(4,8) "Four nearest actor body rows";
  output Real actorBody[8]=pedestrian.body;
  input Boolean controlledFacing=false;
  input Real facing=0;
  input Integer previewPose=0 "0 world motion, 1 standing, 2 walking, 3 seated, 4 hiking";
  Real previewWalk(start=0,fixed=true),previewSit(start=0,fixed=true),previewHike(start=0,fixed=true);
  output Real jointAngles[14,2]=if previewPose==0 then pedestrian.jointAngles else
    RumPakStd.Entities.Pedestrian.Momentum.jointAngles(2*Modelica.Constants.pi*time/1.05,previewWalk,previewSit,previewHike);
  output Real stature=pedestrian.stature;
  output Real shapeWeights[117]=pedestrian.shapeWeights;
  output Real proportions[4]=pedestrian.proportions;
  output Real garmentEase=pedestrian.garmentEase;
  output Integer look[12]=pedestrian.look;
  input Real velocityENU[2](each unit="m/s")={1,0};
  RumPakStd.Entities.Pedestrian.Walker pedestrian(controlledFacing=controlledFacing,facing=facing,nBodies=4,bodies=nearby,appearance=appearance,spawnOffset=spawnOffset,startXY={-4,7},velocityENU=velocityENU,id=1);
  output RumPakStd.Entities.Pedestrian.AnimationState animation=pedestrian.animation;
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=RumPakStd.Entities.Pedestrian.linkCount);
equation
  der(previewWalk)=((if previewPose==2 then 1 else 0)-previewWalk)/.16;
  der(previewSit)=((if previewPose>=3 then 1 else 0)-previewSit)/.18;
  der(previewHike)=((if previewPose==4 then 1 else 0)-previewHike)/.22;
  connect(pedestrian.rendered,render.entities[1]);
end PedestrianWalk;
