within Rumoca.Marine.Sailing;
model FleetCollision "Sampled hull contacts against vessels and wildlife"
  parameter Real kind;
  parameter Real contactPeriod(unit="s")=2*Rumoca.Simulation.Systems.contactTick;
  parameter Real wildlifeLength(unit="m")=0 "Hull length for wildlife contact, zero disables wildlife";
  parameter Real wildlifeHalfWidth(unit="m")=0,wildlifeSpacing(unit="m")=0,wildlifeDraft(unit="m")=0;
  input Real wildlifeMass(unit="kg")=0 "Vessel mass for wildlife contact";
  input Real animals[2,6]=zeros(2,6) "Legacy whale and shark poses in ENU";
  input Real animalTraffic[10,9]=zeros(10,9) "Moving wildlife poses and velocities in ENU";
  input Real animalJoints[10,4]=zeros(10,4) "Wildlife articulation";
  discrete output Real animalWrench[6](each start=0,each fixed=true) "Wildlife force and moment in ENU";
  input Real pose[7],tilt[2],traffic[4,9],trafficTilt[4,2],sceneTraffic[6,9],sceneTilt[6,2],collisionRank;
  discrete output Real peerForce[3](each start=0,each fixed=true),peerContact[4](each start=0,each fixed=true);
  discrete output Real sceneForce[3](each start=0,each fixed=true),sceneContact[6](each start=0,each fixed=true),committeeReaction[3](each start=0,each fixed=true);
equation
  when sample(0,contactPeriod) then
    animalWrench=if wildlifeLength>0 and (max(animals[:,1])>.5 or max(animalTraffic[:,1])>.5) then
      wildlifeContact(animals,{pose[1],pose[2],pose[7],tilt[1],tilt[2],pose[3]},pose[4:6],
        wildlifeMass,wildlifeLength,wildlifeHalfWidth,wildlifeSpacing,wildlifeDraft,animalTraffic,animalJoints)
      else zeros(6);
    (sceneForce,sceneContact,committeeReaction)=HullContact.contactWrench(if kind<1.5 then pre(pose) else pose,sceneTraffic,kind,if kind<1.5 then pre(tilt) else tilt,sceneTilt,collisionRank);
    (peerForce,peerContact)=HullContact.contactWrench(if kind<1.5 then pre(pose) else pose,traffic,kind,if kind<1.5 then pre(tilt) else tilt,trafficTilt,collisionRank);
  end when;
end FleetCollision;
