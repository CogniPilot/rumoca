// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
package Gait "Walking references in the G1 training coordinates"
  import Rig=RumPakStd.Entities.UnitreeG1.Data;
  constant Real heel=Rig.endpointA[9,1],toe=Rig.endpointB[9,1];
  constant Real flank=Rig.endpointA[12,1],width=Rig.endpointA[12,2];
  constant Real sole=Rig.radius[9]-Rig.endpointA[9,3],ankle=sole-Rig.offset[6,3];
  constant Real track=Rig.offset[1,2]+Rig.offset[2,2]+Rig.offset[4,2]+Rig.offset[5,2];
  constant Real thigh[3]=Rig.offset[2,:]+Rig.mount[2,:,:]*(Rig.offset[3,:]+Rig.offset[4,:]);
  constant Real upper=sqrt(thigh[1]^2+thigh[3]^2),lower=-Rig.offset[5,3];
  constant Real neutral=-upper*sin(Rig.home[8])-lower*sin(Rig.home[8]+Rig.home[11]);

  function stride "Stance cancels forward velocity. Swing clears the surface between steps"
    input Real cycles,cadence,velocity,spin,moving;
    output Real feet[2,2];
  protected
    Real phase,u,amplitude,side;
  algorithm
    for k in 1:2 loop
      side:=if k==1 then 1 else -1;
      phase:=mod(cycles+(k-1)*0.5,1);
      amplitude:=(velocity-side*track*spin)/(4*cadence);
      u:=max(0,2*phase-1);
      feet[k,1]:=amplitude*(if phase<0.5 then 1-4*phase else 2*u*u*(3-2*u)-1);
      feet[k,2]:=0.073*moving*16*u*u*(1-u)^2;
    end for;
  end stride;

  function sites "Probe each sole's heel, toe and outer edge, and the ground at the body origin"
    input Real xy[2],heading,feet[2,2];
    output Real samples[7,3];
  protected
    Real forward[2],left[2],center[2],side;
  algorithm
    forward:={cos(heading),sin(heading)};
    left:={-sin(heading),cos(heading)};
    samples:=zeros(7,3);
    samples[1,1:2]:=xy;
    for k in 1:2 loop
      side:=if k==1 then 1 else -1;
      center:=xy+(feet[k,1]+neutral)*forward+side*track*left;
      samples[2*k,1:2]:=center+heel*forward;
      samples[2*k+1,1:2]:=center+toe*forward;
      samples[5+k,1:2]:=center+flank*forward+side*width*left;
    end for;
  end sites;

  function targets "Solve each two-link leg after selecting a reachable pelvis height"
    input Real xy[2],heading,feet[2,2],ground[7],bend,moving;
    output Real q[36];
  protected
    Real x[2],z[2],pitch[2],roll[2],slope,crossSlope,base,pelvis,drop,knee,hip;
    Integer j;
  algorithm
    q:=Rig.home;
    pelvis:=ground[1]+Rig.home[3]-0.11*bend-0.014*moving;
    for k in 1:2 loop
      slope:=(ground[2*k+1]-ground[2*k])/(toe-heel);
      base:=ground[2*k]-heel*slope;
      crossSlope:=(ground[5+k]-base-flank*slope)/(if k==1 then width else -width);
      pitch[k]:=-atan(slope);
      roll[k]:=min(Rig.jointRange[6,2],max(Rig.jointRange[6,1],atan(crossSlope*cos(pitch[k]))));
      x[k]:=feet[k,1]+neutral+ankle*sin(pitch[k]);
      z[k]:=base+feet[k,2]+(ankle+sole*(1/cos(roll[k])-1))*cos(pitch[k]);
      pelvis:=min(pelvis,z[k]-Rig.offset[1,3]+sqrt(max(0,(upper+lower-0.002)^2-x[k]^2)));
    end for;
    q[1:3]:={xy[1],xy[2],pelvis};
    q[4:7]:={cos(heading/2),0,0,sin(heading/2)};
    for k in 1:2 loop
      j:=8+6*(k-1);
      drop:=pelvis+Rig.offset[1,3]-z[k];
      knee:=acos(min(1,max(-1,(x[k]^2+drop^2-upper^2-lower^2)/(2*upper*lower))));
      hip:=atan2(-x[k],drop)-atan2(lower*sin(knee),upper+lower*cos(knee));
      q[j]:=hip;
      q[j+3]:=knee;
      q[j+4]:=pitch[k]-hip-knee;
      q[j+5]:=roll[k];
      q[23+7*(k-1)]:=0.2+1.65*feet[k,1];
    end for;
    q[20]:=0.28*(feet[1,1]-feet[2,1]);
    q[21]:=0.55*(feet[1,2]-feet[2,2]);
    q[22]:=0.08*moving+0.15*bend;
    for i in 1:29 loop
      q[i+7]:=max(Rig.jointRange[i,1],min(Rig.jointRange[i,2],q[i+7]));
    end for;
  end targets;

  function frames "Use the training plant's parent tree and joint mounts for every link"
    input Real q[36];
    output Real links[30,7];
  protected
    Real positions[30,3],orientations[30,4];
  algorithm
    (positions,orientations):=Rumoca.MultiBodyLie.FusedKinematics.poses(
      Rig.parent,Rig.offset,Rig.mountOrientation,Rig.axis,q,1);
    links:=cat(2,positions,orientations);
  end frames;
  annotation(Documentation(info="<html>
<p><code>stride</code> moves the supporting foot backwards relative to the advancing body. Use
<code>sites</code> to inspect the heel, toe and outer sole points during this part of the
cycle.</p>
</html>"));
end Gait;
