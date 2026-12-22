within RumPakStd.Entities.Pedestrian;
model Rider "Animated passenger or hiking crew at a vehicle seat"
  output Real jointAngles[14,2]=Momentum.jointAngles(0,0,1,hike);
  extends Rumoca.Simulation.Robotics.MountedEntity(rendered(final maxLinks=linkCount));
  extends Character;
  output AnimationState animation=AnimationState(distance=0,speed=0,seated=true,hike=min(1,max(0,hike)));
  input Real hike(min=0,max=1)=0 "Zero sits upright, one leans back and extends the legs";
equation
  rendered.nLinks=linkCount;
  rendered.linkPose=bodyPose(rendered.pose.r,rendered.pose.q,0,true,min(1,max(0,hike)),stature/1.72);
end Rider;
