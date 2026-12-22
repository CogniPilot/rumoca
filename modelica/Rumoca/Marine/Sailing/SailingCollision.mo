within Rumoca.Marine.Sailing;
model SailingCollision "Hull, rig and terrain contacts for sailing vessels"
  parameter Boolean catamaran;
  parameter Real stationX[7],beamHalf[7],halfSpacing,obstacles[:,7];
  input Real east,north,heave,heading,heel,pitch,rotation[3,3],ve,vn,vertical,surge,sway,spin[3],yawRate,rollRate,pitchRate;
  extends FleetCollision(final kind=if catamaran then 1 else 0,
    pose={east,north,heading,ve,vn,yawRate,heave},tilt={heel,pitch});
  input Real rigCollision[19,7],rigContactCapsules[28,7],rigContactVertices[64,3];
  input Real trafficRigCapsules[4,28,7],trafficRigVertices[4,64,3],trafficRigRates[4,3];
  input Real sceneRigCapsules[6,28,7],sceneRigVertices[6,64,3],sceneRigRates[6,3];
  output Real shoreWrench[6],sandShoreWrench[6];
  discrete output Real rigPeerContact[4](each start=0,each fixed=true),rigSceneContact[6](each start=0,each fixed=true);
  discrete output Real rigPeerWrench[6](each start=0,each fixed=true),rigSceneWrench[6](each start=0,each fixed=true);
  final parameter Real platformContactCorners[32,4,3]=Shore.hobiePlatform();
  final parameter Real pontoonContactVertices[96,3]=Shore.pontoonVertices();
  final parameter Integer pontoonContactFaces[188,3]=Shore.pontoonFaces();
  discrete Real rockShoreWrench[6](each start=0,each fixed=true);
  discrete Real rigShoreWrench[6](each start=0,each fixed=true);
  discrete Real sandManifold[6,7](each start=0,each fixed=true);
  function rigTerrainContact "Terrain reaction of the standing rig and rudders"
    input Real pos[3],heading,rotation[3,3],velocity[3],spin[3],shapes[19,7];
    output Real wrench[6];
  protected
    Real cs,sn,arm[3],p[3],delta[3],contact[5],force[3],lever[3],peak;
    Real start[3],finish[3],center[3],extent[3],radius;
    Integer intervals;
  algorithm
    wrench:=zeros(6);
    if Shore.aboveFlatBottom(pos[1],pos[2],pos[3],8.7) then return;end if;
    cs:=cos(heading);sn:=sin(heading);
    for i in 1:19 loop
      start:=rotation*shapes[i,1:3];
      finish:=rotation*shapes[i,4:6];
      center:=(start+finish)/2;
      extent:=(finish-start)/2;
      radius:=shapes[i,7];
      // skinContact measures distance along the normal. Sand grid slopes are
      // bounded by 7 east and 9 north, so 12 radii cover the vertical offset.
      if not Shore.clearOfShore(pos[1]+cs*center[1]-sn*center[2],pos[2]+sn*center[1]+cs*center[2],
        pos[3]+min(start[3],finish[3])-12*radius-1e-8,sqrt(extent[1]^2+extent[2]^2)+radius+1e-8) then
        delta:=shapes[i,4:6]-shapes[i,1:3];
        intervals:=if i<=7 then 5 elseif i<=13 then 9 else 3;
        peak:=0;force:=zeros(3);lever:=zeros(3);
        for j in 0:9 loop
          if j>intervals then break;end if;
          arm:=rotation*(shapes[i,1:3]+j/intervals*delta);
          p:=pos+{cs*arm[1]-sn*arm[2],sn*arm[1]+cs*arm[2],arm[3]};
          if not Shore.aboveFlatBottom(p[1],p[2],p[3],radius) then
            contact:=Shore.skinContact(p,cs,sn,velocity+cross(spin,arm),if i<=13 then 16 else 85,radius);
            if contact[4]>peak then
              peak:=contact[4];force:=contact[1:3];lever:=arm;
            end if;
          end if;
        end for;
        wrench:=wrench+cat(1,force,cross(lever,force));
      end if;
    end for;
  end rigTerrainContact;

equation
  sandShoreWrench=if catamaran then Shore.sandManifoldWrench({east,north,heave},heading,rotation,{surge,sway,vertical},spin,sandManifold) else zeros(6);
  shoreWrench=(if catamaran then sandShoreWrench else Shore.contact({east,north,heave},heading,rotation,{surge,sway,vertical},spin,stationX,beamHalf,halfSpacing,true))+rigShoreWrench+rockShoreWrench;
  when sample(0,.02) then
    sandManifold=if catamaran then Shore.hobieSandManifold({pre(east),pre(north),pre(heave)},pre(heading),pre(rotation),
      halfSpacing,pontoonContactVertices,pontoonContactFaces) else zeros(6,7);
    rockShoreWrench=if catamaran and abs(pre(east)-36)<31 and abs(pre(north)-40)<26 then
      Shore.hobieRockContact({pre(east),pre(north),pre(heave)},pre(heading),pre(rotation),{pre(surge),pre(sway),pre(vertical)},pre(spin),
        halfSpacing,platformContactCorners,pontoonContactVertices,pontoonContactFaces,Shore.rocks,Shore.planes)
      else zeros(6);
    rigShoreWrench=if catamaran then rigTerrainContact({pre(east),pre(north),pre(heave)},pre(heading),pre(rotation),
      {pre(surge),pre(sway),pre(vertical)},pre(spin),pre(rigCollision)) else zeros(6);
    if catamaran then
      (rigPeerWrench,rigPeerContact)=Rumoca.Marine.Sailing.RigContact.rigLoads({pre(east),pre(north),pre(heave)},Rumoca.Marine.Sailing.RigContact.bodyRotation(pre(heading),pre(heel),pre(pitch)),
        {pre(ve),pre(vn),pre(vertical)},Rumoca.Marine.Sailing.RigContact.angularVelocity(pre(heading),pre(pitch),pre(yawRate),pre(rollRate),pre(pitchRate)),pre(rigContactCapsules),pre(rigContactVertices),.02,
        traffic,trafficTilt,trafficRigRates,trafficRigCapsules,trafficRigVertices);
      (rigSceneWrench,rigSceneContact)=Rumoca.Marine.Sailing.RigContact.rigLoads({pre(east),pre(north),pre(heave)},Rumoca.Marine.Sailing.RigContact.bodyRotation(pre(heading),pre(heel),pre(pitch)),
        {pre(ve),pre(vn),pre(vertical)},Rumoca.Marine.Sailing.RigContact.angularVelocity(pre(heading),pre(pitch),pre(yawRate),pre(rollRate),pre(pitchRate)),pre(rigContactCapsules),pre(rigContactVertices),.02,
        sceneTraffic,sceneTilt,sceneRigRates,sceneRigCapsules,sceneRigVertices);
    else
      rigPeerWrench=zeros(6);rigPeerContact=zeros(4);
      rigSceneWrench=zeros(6);rigSceneContact=zeros(6);
    end if;
  end when;
end SailingCollision;
