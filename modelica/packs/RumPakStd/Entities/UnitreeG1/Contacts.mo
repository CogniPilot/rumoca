// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
within RumPakStd.Entities.UnitreeG1;
package Contacts "Compliant floor and self-contact loads for the G1"
  import C = Rumoca.Collision;

  function slidingCoefficient "Per-world floor override for both soles"
    input Integer pairIndex;
    input Real footFriction;
    output Real friction;
  algorithm
    friction := if Data.contactDimension[pairIndex] == 3 then Data.slidingFriction[pairIndex] else 0;
    if footFriction >= 0 and ((pairIndex >= 6 and pairIndex <= 12)
        or (pairIndex >= 17 and pairIndex <= 23)) then
      friction := footFriction;
    end if;
  end slidingCoefficient;

protected
  function loads "Equal and opposite forces at one common point in world axes"
    input C.ContactPoint point;
    input Integer pairIndex;
    input Real vA[3], wA[3], vB[3], wB[3];
    input Real footFriction;
    output Real wrenchA[6], wrenchB[6];
    output Integer loaded;
  protected
    Real armA[3], armB[3], relative[3], force[3];
    Real speed, depth, normalLoad, friction;
  algorithm
    armA := point.armA - 0.5*point.gap*point.n;
    armB := point.armB + 0.5*point.gap*point.n;
    relative := vA + cross(wA,armA) - vB - cross(wB,armB);
    speed := relative*point.n;
    depth := max(0,-point.gap);
    normalLoad := max(0,4000*depth - 22*min(1,depth/0.001)*speed);
    friction := slidingCoefficient(pairIndex,footFriction);
    force := C.regularizedSlidingForce(point.n,relative-speed*point.n,normalLoad,
      friction,0.015 + friction*normalLoad/20);
    wrenchA := cat(1,cross(armA,force),force);
    wrenchB := cat(1,cross(armB,-force),-force);
    loaded := if normalLoad > 0 then 1 else 0;
  end loads;

public
  function wrenches "Evaluate the explicit geometry pairs and collect body loads"
    input Real position[30,3] "World position of each body origin";
    input Real rotation[30,3,3] "Body to world rotation";
    input Real velocity[30,3] "Body origin velocity in world axes";
    input Real angular[30,3] "Body angular velocity in world axes";
    input Real footFriction = -1 "Override floor friction for the 14 foot pairs if nonnegative";
    input Real ground[66]=zeros(66) "Heights below the two endpoints of each ground pair";
    input Real boxes[:,7]=zeros(0,7);
    output Real bodyWrench[30,6] "Torque about origin then force, both in body axes";
    output Integer active "Number of contact points carrying a positive normal load";
    output Real minGap(unit="m") "Minimum signed gap among all eligible pairs";
  protected
    Real center[33,3], axis[33,3], halfLength[33], bound[33];
    Real shaft[3], delta[3], arm[3], wrenchA[6], wrenchB[6];
    Integer i, j, a, b, loaded;
    C.ContactPoint point;
  algorithm
    bodyWrench := zeros(30,6);
    active := 0;
    minGap := 0;
    for g in 1:33 loop
      a := Data.body[g];
      center[g,:] := rotation[a,:,:]*((Data.endpointA[g,:]+Data.endpointB[g,:])/2);
      shaft := rotation[a,:,:]*(Data.endpointB[g,:]-Data.endpointA[g,:]);
      halfLength[g] := sqrt(shaft*shaft)/2;
      axis[g,:] := if halfLength[g] > 0 then shaft/(2*halfLength[g]) else {1,0,0};
      bound[g] := halfLength[g]+Data.radius[g];
    end for;
    // The first 33 pairs put the floor opposite every robot geometry.
    for k in 1:33 loop
      i := Data.pair[k,2];
      a := Data.body[i];
      for p in 1:(if halfLength[i] > 0 then 2 else 1) loop
        arm := center[i,:]+(2*p-3)*halfLength[i]*axis[i,:];
        point := C.surfacePoint(position[a,:],arm,Data.radius[i],ground[2*k-2+p],boxes);
        minGap := if k == 1 and p == 1 then point.gap else min(minGap,point.gap);
        if point.gap < 0 then
          (wrenchA,wrenchB,loaded) := loads(point,k,velocity[a,:],angular[a,:],zeros(3),zeros(3),footFriction);
          bodyWrench[a,:] := bodyWrench[a,:]+wrenchA;
          active := active+loaded;
        end if;
      end for;
    end for;
    for k in 34:502 loop
      i := Data.pair[k,1];
      j := Data.pair[k,2];
      a := Data.body[i];
      b := Data.body[j];
      delta := (position[a,:]-position[b,:])+(center[i,:]-center[j,:]);
      // Even a separated pair needs a query if it could reduce minGap.
      if delta*delta <= (bound[i]+bound[j]+max(0,minGap))^2 then
        point := C.capsuleCapsule(position[a,:],center[i,:],axis[i,:],halfLength[i],Data.radius[i],
          position[b,:],center[j,:],axis[j,:],halfLength[j],Data.radius[j]);
        minGap := min(minGap,point.gap);
        if point.gap < 0 then
          (wrenchA,wrenchB,loaded) := loads(point,k,velocity[a,:],angular[a,:],velocity[b,:],angular[b,:],footFriction);
          bodyWrench[a,:] := bodyWrench[a,:]+wrenchA;
          bodyWrench[b,:] := bodyWrench[b,:]+wrenchB;
          active := active+loaded;
        end if;
      end if;
    end for;
    for link in 1:30 loop
      bodyWrench[link,1:3] := transpose(rotation[link,:,:])*bodyWrench[link,1:3];
      bodyWrench[link,4:6] := transpose(rotation[link,:,:])*bodyWrench[link,4:6];
    end for;
  end wrenches;

  annotation(Documentation(info="<html>
<p>The collision system samples both ends of each capsule and each sphere once.
Self-contact uses one closest pair of segment points. The moment arms refer to
the midpoint of the two surface witnesses to balance internal loads.</p>
<p>This compliant approximation uses a unilateral 4000 N/m spring per point.
The 22 N s/m damper ramps in over the first millimetre. At 5 ms each damper
contributes at most 0.11 kg of impulse per unit closing speed. With 28 sole
points sharing 340 N the static compression is about 3 mm. The load-dependent
slip speed bounds the tangential slope at 20 N s/m per point. These are
modeling choices for the forward plant. They do not reproduce MuJoCo's
constraint solver, pyramidal friction, solref or solimp.</p>
</html>"));
end Contacts;
