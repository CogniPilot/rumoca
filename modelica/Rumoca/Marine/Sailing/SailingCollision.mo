within Rumoca.Marine.Sailing;
model SailingCollision "Hull and rig contact with other vessels and swimmers"
  parameter Boolean catamaran;
  input Real east,north,heave,heading,heel,pitch,ve,vn,vertical,yawRate,rollRate,pitchRate;
  extends FleetCollision(final kind=if catamaran then 1 else 0,
    pose={east,north,heading,ve,vn,yawRate,heave},tilt={heel,pitch});
  input Real rigContactCapsules[28,7],rigContactVertices[64,3];
  input Real trafficRigCapsules[4,28,7],trafficRigVertices[4,64,3],trafficRigRates[4,3];
  input Real sceneRigCapsules[6,28,7],sceneRigVertices[6,64,3],sceneRigRates[6,3];
  discrete output Real rigPeerContact[4](each start=0,each fixed=true),rigSceneContact[6](each start=0,each fixed=true);
  discrete output Real rigPeerWrench[6](each start=0,each fixed=true),rigSceneWrench[6](each start=0,each fixed=true);
equation
  when sample(0,contactPeriod) then
    if catamaran then
      (rigPeerWrench,rigPeerContact)=Rumoca.Marine.Sailing.RigContact.rigLoads({pre(east),pre(north),pre(heave)},Rumoca.Marine.Sailing.RigContact.bodyRotation(pre(heading),pre(heel),pre(pitch)),
        {pre(ve),pre(vn),pre(vertical)},Rumoca.Marine.Sailing.RigContact.angularVelocity(pre(heading),pre(pitch),pre(yawRate),pre(rollRate),pre(pitchRate)),pre(rigContactCapsules),pre(rigContactVertices),contactPeriod,
        traffic,trafficTilt,trafficRigRates,trafficRigCapsules,trafficRigVertices);
      (rigSceneWrench,rigSceneContact)=Rumoca.Marine.Sailing.RigContact.rigLoads({pre(east),pre(north),pre(heave)},Rumoca.Marine.Sailing.RigContact.bodyRotation(pre(heading),pre(heel),pre(pitch)),
        {pre(ve),pre(vn),pre(vertical)},Rumoca.Marine.Sailing.RigContact.angularVelocity(pre(heading),pre(pitch),pre(yawRate),pre(rollRate),pre(pitchRate)),pre(rigContactCapsules),pre(rigContactVertices),contactPeriod,
        sceneTraffic,sceneTilt,sceneRigRates,sceneRigCapsules,sceneRigVertices);
    else
      rigPeerWrench=zeros(6);rigPeerContact=zeros(4);
      rigSceneWrench=zeros(6);rigSceneContact=zeros(6);
    end if;
  end when;
end SailingCollision;
