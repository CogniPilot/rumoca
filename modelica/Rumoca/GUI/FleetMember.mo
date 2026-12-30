within Rumoca.GUI;
record FleetMember "Wire identity and services offered by one selectable fleet member"
  parameter String id "Stable identity for saved sessions and peers";
  parameter String label;
  parameter String world;
  parameter String role "Control station, shared by interchangeable hulls";
  parameter String runtime "System instance in the world";
  parameter String category;
  parameter String starts="default",poseInput="" "Start menu profile and optional pose receiver";
  parameter Boolean catamaran=false "Twin-hull sailing start and peer selection";
  parameter String trainingTask="" "Empty for members without a training plant";
  parameter String asset="",launchBoat="";
  parameter Boolean previewOnly=false;
  parameter String npc="",peerPose="",wake="";
  parameter Integer peerHullClass(min=0)=0 "Zero for members without a hull packet";
  parameter Boolean npcRace=false,landingDeck=false,sternLift=false,alongsideDive=false;
  parameter Boolean engine=false,fuel=false,anchor=false,bilge=false;
  parameter Boolean groundStation=false,liftRider=false;
end FleetMember;
