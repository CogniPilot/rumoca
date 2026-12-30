// SPDX-License-Identifier: MulanPSL-2.0
within RumPakStd.Entities.AgibotA3Ultra;
function walkingFrames "Rotate the training mesh around the A3 standing pivots, keeping each foot level"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  input Real origin[3],orientation[4],phase,drive;
  output Real pose[16,7];
protected
  constant Integer parent[16]={0,1,1,3,4,4,1,7,8,8,1,11,12,1,14,15};
  constant Real pivot[16,3]=[0,0,0;-.006,0,1.369;
    -.006,.150,1.363;-.060,.25,1.09;.04,.26,.88;.04,.26,.88;
    -.006,-.150,1.363;-.060,-.25,1.10;.04,-.27,.89;.04,-.27,.89;
    0,.12,.89;.08,.13,.49;.06,.14,.07;0,-.12,.89;.08,-.13,.49;.06,-.14,.07];
  Real angle[16],swing,leftLift,rightLift;
  Real offset[16,3],rotation[16,4];
algorithm
  swing:=drive*.30*cos(phase);
  leftLift:=abs(drive)*.25*max(0,sin(phase));
  rightLift:=abs(drive)*.25*max(0,-sin(phase));
  angle:={0,0,-swing,-.8*swing,-.8*swing,-.8*swing,swing,.8*swing,.8*swing,.8*swing,
    swing-leftLift,swing+leftLift,0,-swing-rightLift,-swing+rightLift,0};
  offset:=zeros(16,3);
  rotation:=zeros(16,4);
  pose:=zeros(16,7);
  offset[1,:]:=origin;
  rotation[1,:]:=orientation;
  pose[1,:]:=cat(1,origin,orientation);
  for i in 2:16 loop
    rotation[i,:]:=Quat.product(orientation,{cos(angle[i]/2),0,sin(angle[i]/2),0});
    offset[i,:]:=offset[parent[i],:]+Quat.rotate(rotation[parent[i],:],pivot[i,:])
      -Quat.rotate(rotation[i,:],pivot[i,:]);
    pose[i,:]:=cat(1,offset[i,:],rotation[i,:]);
  end for;
end walkingFrames;
