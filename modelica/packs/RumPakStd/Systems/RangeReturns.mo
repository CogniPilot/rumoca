within RumPakStd.Systems;
model RangeReturns "World system sampling first returns from static boxes and a local ground plane"
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  parameter Integer nRays(min=1);
  parameter Real directions[nRays,3] "Unit directions in sensor FLU";
  parameter Real nearRange(unit="m",min=0)=0.1;
  parameter Real farRange(unit="m",min=0)=40;
  parameter Real period(unit="s",min=Modelica.Constants.small)=0.1;
  Rumoca.Simulation.Robotics.SensedSlot sensor(final nTruth=nRays) "Ranges in metres, zero for no valid return";
  discrete output Real stamp(unit="s");
  discrete output Real scanPose[7] "ENU position and scalar-first quaternion at acquisition";

  function trace "One snapshot, with the closest surface occluding everything beyond it"
    input Real origin[3],rotation[3,3],rays[:,3],boxes[:,7],floorZ,nearLimit,farLimit;
    output Real ranges[size(rays,1)];
  protected
    Real ray[3],localR[3,3],c,s,lo,hi,best;
  algorithm
    ranges:=zeros(size(rays,1));
    for i in 1:size(rays,1) loop
      ray:=rotation*rays[i,:];
      best:=if ray[3]<-1e-10 and origin[3]>=floorZ then (floorZ-origin[3])/ray[3] else farLimit+1;
      for j in 1:size(boxes,1) loop
        if min(boxes[j,4:6])>0 then
          c:=cos(boxes[j,7]);
          s:=sin(boxes[j,7]);
          localR:=[c,s,0;-s,c,0;0,0,1];
          (lo,hi):=Rumoca.Collision.slabInterval(localR*(origin-boxes[j,1:3]),
            localR*ray,-boxes[j,4:6],boxes[j,4:6],1e-10);
          if hi>=lo and hi>=0 then
            best:=min(best,if lo>=0 then lo else hi);
          end if;
        end if;
      end for;
      ranges[i]:=if best>=nearLimit and best<=farLimit then best else 0;
    end for;
  end trace;
equation
  assert(farRange>nearRange,"Range limits must be ordered");
  when sample(0,period) then
    stamp=time;
    scanPose=cat(1,sensor.pose.r,sensor.pose.q);
    sensor.truth=trace(sensor.pose.r,Rumoca.LieGroups.SO3.Quat.to_DCM(sensor.pose.q),
      directions,world.collision.boxes,world.terrain(sensor.pose.r,time,world.data),nearRange,farRange);
  end when;
end RangeReturns;
