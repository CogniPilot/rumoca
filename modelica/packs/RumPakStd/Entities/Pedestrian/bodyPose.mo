within RumPakStd.Entities.Pedestrian;
function bodyPose "World poses of the ten rigid segments of an adult figure"
  input Real origin[3],orientation[4],stride "Stride swing in radians";
  input Boolean riding=false;
  input Real hike(min=0,max=1)=0 "Recline from sitting to hiking out";
  input Real scale=1;
  output Real links[linkCount,7];
protected
  Real hip[3],shoulder[3],knee[3],elbow[3],center[linkCount,3],angle[linkCount];
  Real thigh,shin,arm,forearm,side,lean;
  Integer row;
algorithm
  center:=zeros(linkCount,3);
  angle:=zeros(linkCount);
  lean:=if riding then -.85*min(1,max(0,hike))-.06 else .025;
  hip:={0,0,if riding then .09 else .86};
  angle[1]:=lean;
  angle[2]:=.5*lean;
  center[1,:]:=hip+.30*{sin(lean),0,cos(lean)};
  center[2,:]:=hip+.62*{sin(lean),0,cos(lean)}+.10*{sin(angle[2]),0,cos(angle[2])};
  for k in 1:2 loop
    row:=3+4*(k-1);
    side:=if k==1 then 1 else -1;
    thigh:=if riding then -1.42 else side*stride;
    shin:=if riding then -.10-1.05*hike else thigh+.55*max(0,-side*stride);
    arm:=if riding then -.47 else -.68*side*stride;
    forearm:=arm-(if riding then 1.04 else .28);
    center[row,:]:=hip+{0,side*.097,0}-.21*{sin(thigh),0,cos(thigh)};
    knee:=center[row,:]-.21*{sin(thigh),0,cos(thigh)};
    center[row+1,:]:=knee-.21*{sin(shin),0,cos(shin)};
    shoulder:=hip+.51*{sin(lean),0,cos(lean)}+{0,side*.209,0};
    center[row+2,:]:=shoulder-.147*{sin(arm),0,cos(arm)};
    elbow:=center[row+2,:]-.147*{sin(arm),0,cos(arm)};
    center[row+3,:]:=elbow-.14*{sin(forearm),0,cos(forearm)};
    angle[row:row+3]:={thigh,shin,arm,forearm};
  end for;
  for i in 1:linkCount loop
    links[i,:]:=cat(1,origin+Rumoca.LieGroups.SO3.Quat.rotate(orientation,scale*center[i,:]),
      Rumoca.LieGroups.SO3.Quat.product(orientation,{cos(angle[i]/2),0,sin(angle[i]/2),0}));
  end for;
end bodyPose;
