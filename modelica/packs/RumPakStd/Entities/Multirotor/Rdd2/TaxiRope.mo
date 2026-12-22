within RumPakStd.Entities.Multirotor.Rdd2;
model TaxiRope "Six tension-only line elements and a weighted grab loop on a moving winch"
  input Real previous[6,6]=zeros(6,6) "Node offsets and relative velocities in ENU";
  input Real elapsed=0, paidLength=1.55, previousLength=1.55;
  input Real relativeWind[3]=zeros(3), anchorAcceleration[3]=zeros(3), grasp=0, jaw[3]=zeros(3), jawVelocity[3]=zeros(3), gripLimit=12;
  output Real nodes[6,6];
  function advance
    input Real previousState[6,6], elapsed, paid, lastPaid, wind[3], acceleration[3], attached, beak[3], beakRate[3], limit;
    output Real state[6,6];
  protected
    Real force[6,3], lineForce[3], tension, lead[3], slip[3], airSlip[3], axis[3], mass[6], reaction[3], span, dt;
    Integer steps;
  algorithm
    state:=previousState;
    steps:=50;
    dt:=min(0.04,max(0,elapsed))/steps;
    for sub in 1:50 loop
      span:=max(0.008,(lastPaid+(paid-lastPaid)*sub/steps)/6);
      for i in 1:6 loop
        mass[i]:=0.025*span+(if i==6 then 0.05 else 0.002);
        airSlip:=wind-state[i,4:6];
        force[i,:]:=mass[i]*({0,0,-9.80665}-acceleration);
        lead:=if i==1 then state[i,1:3] else state[i,1:3]-state[i-1,1:3];
        axis:=lead/max(0.0001,sqrt(lead*lead));
        airSlip:=airSlip-(airSlip*axis)*axis;
        force[i,:]:=force[i,:]+0.66*(0.006*span+(if i==6 then 0.002 else 0))*sqrt(airSlip*airSlip)*airSlip;
      end for;
      if attached>0.5 then
        // Evaluate the mating impedance at every cable substep. Delaying a
        // previously measured force by a display frame destabilizes this light loop.
        reaction:=210*(state[6,1:3]-beak-sub*dt*beakRate)+5*(state[6,4:6]-beakRate);
        force[6,:]:=force[6,:]-reaction*min(1,limit/max(0.001,sqrt(reaction*reaction)));
      end if;
      for i in 1:6 loop
        lead:=if i==1 then state[i,1:3] else state[i,1:3]-state[i-1,1:3];
        slip:=if i==1 then state[i,4:6] else state[i,4:6]-state[i-1,4:6];
        (lineForce,tension):=Rumoca.MultiBodyLie.Forces.tensionOnlyLine(lead,slip,span,1000,1.3);
        force[i,:]:=force[i,:]+lineForce;
        if i>1 then force[i-1,:]:=force[i-1,:]-lineForce;end if;
      end for;
      for i in 1:6 loop
        state[i,4:6]:=state[i,4:6]+dt*force[i,:]/mass[i];
        state[i,1:3]:=state[i,1:3]+dt*state[i,4:6];
      end for;
    end for;
  end advance;
equation
  nodes=advance(previous,elapsed,paidLength,previousLength,relativeWind,anchorAcceleration,grasp,jaw,jawVelocity,gripLimit);
end TaxiRope;
