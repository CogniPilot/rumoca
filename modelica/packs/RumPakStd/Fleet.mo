within RumPakStd;
model Fleet "Open Ocean and wave basin control stations and peer services"
  constant Rumoca.GUI.FleetMember hobie(id="hobie",label="Hobie 16",world="ocean",
    starts="sailing",poseInput="surface",catamaran=true,
    role="boat",runtime="sailing",category="sailboat",asset="hobie",
    trainingTask="hobie16",launchBoat="Hobie16",npc="vessel",npcRace=true,
    peerPose="rigged",peerHullClass=1,landingDeck=true,wake="twin");
  constant Rumoca.GUI.FleetMember diver(id="diver",label="Scuba diver",world="ocean",
    starts="diver",poseInput="diver",
    role="diver",runtime="habitat",category="animal",trainingTask="diver",
    npc="animal",peerPose="hosted",alongsideDive=true);
  constant Rumoca.GUI.FleetMember motorboat(id="motorboat",label="Sea Ray Sundancer 320",world="ocean",
    starts="powered",poseInput="surface",
    role="motorboat",runtime="motorboat",category="powerboat",trainingTask="motorboat",
    npc="vessel",peerPose="rigid",peerHullClass=3,landingDeck=true,sternLift=true,
    engine=true,fuel=true,anchor=true,bilge=true,wake="planing");
  constant Rumoca.GUI.FleetMember whaler(id="whaler",label="Boston Whaler 190",world="ocean",
    starts="powered",poseInput="surface",
    role="whaler",runtime="whaler",category="powerboat",asset="boston-whaler-190",trainingTask="whaler",
    peerPose="rigid",engine=true,fuel=true,anchor=true,bilge=true,wake="planing");
  constant Rumoca.GUI.FleetMember sloop(id="sloop",label="Pilothouse sloop",world="ocean",
    starts="sailing",poseInput="surface",
    role="boat",runtime="sloop",category="sailboat",asset="sloop-hull",
    trainingTask="sailboat",launchBoat="Sailboat",npc="vessel",peerPose="rigged",
    peerHullClass=2,landingDeck=true,wake="single");
  constant Rumoca.GUI.FleetMember drone(id="drone",label="RDD2 drone",world="ocean",
    starts="flight",poseInput="drone",
    role="drone",runtime="flight",category="aircraft",trainingTask="drone",
    npc="vessel",peerPose="rigid",groundStation=true);
  constant Rumoca.GUI.FleetMember sub(id="sub",label="Piccard Sub",world="ocean",
    starts="sub",poseInput="sub",
    role="sub",runtime="submarine",category="submarine",asset="survey-pressure-housing",
    trainingTask="submarine",npc="vessel",peerPose="rigid",liftRider=true);
  constant Rumoca.GUI.FleetMember whale(id="whale",label="Humpback whale",world="ocean",
    role="whale",runtime="habitat",category="animal",trainingTask="whale",npc="animal",peerPose="hosted");
  constant Rumoca.GUI.FleetMember shark(id="shark",label="Great white shark",world="ocean",
    role="shark",runtime="habitat",category="animal",trainingTask="shark",npc="animal",peerPose="hosted");
  constant Rumoca.GUI.FleetMember manta(id="manta",label="Manta ray",world="ocean",
    role="manta",runtime="habitat",category="animal",trainingTask="manta",npc="animal",peerPose="hosted");
  constant Rumoca.GUI.FleetMember gull(id="gull",label="Herring gull",world="ocean",
    role="gull",runtime="habitat",category="animal",trainingTask="gull",npc="gull",peerPose="hosted");
  constant Rumoca.GUI.FleetMember microduck(id="microduck",label="MicroDuck",world="ocean",
    starts="walk",
    role="microduck",runtime="habitat",category="robot",trainingTask="microduck",npc="local");
  constant Rumoca.GUI.FleetMember agibot(id="agibot",label="AgiBot A3 Ultra",world="ocean",
    starts="ramp",poseInput="agibot",
    role="agibot",runtime="habitat",category="robot",previewOnly=true);
  constant Rumoca.GUI.FleetMember onrt(id="onrt",label="ONR Tumblehome",world="basin",
    role="onrt",runtime="onrt",category="ship",trainingTask="onrt");
end Fleet;
