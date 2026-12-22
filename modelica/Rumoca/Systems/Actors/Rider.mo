within Rumoca.Systems.Actors;
model Rider "Animated passenger or hiking crew at a vehicle seat"
  extends Rumoca.Simulation.Robotics.MountedEntity(rendered(final maxLinks=linkCount));
  input Appearance appearance;
  output Integer look[4]=wardrobe(appearance);
  output AnimationState animation=AnimationState(distance=0,speed=0,seated=true,hike=min(1,max(0,hike)));
  input Real hike(min=0,max=1)=0 "Zero sits upright, one leans back and extends the legs";
equation
  rendered.nLinks=linkCount;
  rendered.linkPose=bodyPose(rendered.pose.r,rendered.pose.q,0,true,min(1,max(0,hike)));
end Rider;
