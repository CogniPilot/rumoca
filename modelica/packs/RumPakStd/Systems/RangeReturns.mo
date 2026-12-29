within RumPakStd.Systems;
model RangeReturns "First returns from the shared collision boxes and the world's terrain"
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  input Real enabled=1;
  parameter Integer nRays(min=1);
  parameter Real directions[nRays,3] "Unit directions in sensor FLU";
  parameter Real nearRange(unit="m",min=0)=0.1;
  parameter Real farRange(unit="m",min=0)=40;
  parameter Real period(unit="s",min=Modelica.Constants.small)=0.1;
  Rumoca.Simulation.Robotics.SensedSlot sensor(final nTruth=nRays) "Ranges in metres, zero for no valid return";
  discrete output Real stamp(unit="s");
  discrete output Real scanPose[7] "ENU position and scalar-first quaternion at acquisition";

  function trace "One snapshot, with the closest surface occluding everything beyond it"
    input Real origin[3],rays[:,3],boxes[:,7],terrain[size(rays,1)],nearLimit,farLimit;
    output Real ranges[size(rays,1)];
  protected
    Real ray[3],localR[3,3],c,s,lo,hi,best;
  algorithm
    ranges:=zeros(size(rays,1));
    for i in 1:size(rays,1) loop
      ray:=rays[i,:];
      best:=terrain[i];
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
protected
  discrete Real axes[nRays,3];
equation
  assert(farRange>nearRange,"Range limits must be ordered");
  when sample(0,period) then
    stamp=time;
    scanPose=cat(1,sensor.pose.r,sensor.pose.q);
    axes=directions*transpose(Rumoca.LieGroups.SO3.Quat.to_DCM(sensor.pose.q));
    sensor.truth=if enabled>.5 then trace(sensor.pose.r,axes,world.collision.solids,
      world.terrainRays(sensor.pose.r,axes,farRange,world.terrain(sensor.pose.r,time,world.data)),
      nearRange,farRange) else zeros(nRays);
  end when;
  annotation(Documentation(info="<html>
<p>Connect the instrument's sensed port to <code>sensor</code> and provide
an inner world. Set <code>nRays</code> to the beam count and give each row
of <code>directions</code> a unit vector in sensor forward, left and up
coordinates. <a href=\"modelica://RumPakStd.Tests.LidarReturns\">LidarReturns</a>
shows a moving sensor observing a rotated box and the ground.</p>
<p>Each scan uses the terrain and the world's collision boxes. The closest
surface blocks more distant surfaces even if it falls inside the blind zone.
Returns are in metres. A zero indicates no valid hit between
<code>nearRange</code> and <code>farRange</code>, or a disabled sensor.</p>
<p>Scans start at time zero and repeat every <code>period</code> seconds.
Use <code>stamp</code> and <code>scanPose</code> to interpret a held scan
after the sensor moves. These update even when <code>enabled</code> is
0.5 or lower and the scan contains only zeros.</p>
</html>"));
end RangeReturns;
