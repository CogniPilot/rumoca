within RumPakStd.Entities.Sailboat.Hobie16;
model Telltales "Hinged telltale ribbons driven by local sail pressure"
  input Real frame[12,12] "Anchor, outward unit normal, gravity and aerodynamic pressure per ribbon";
  input Real prior[12,2,3,3] "Present and prior hinge positions in each sail frame";
  input Real clock(unit="s");
  input Real elapsed(unit="s") "Negative on the initial sample";
  output Real ribbon[12,2,3,3];

  function advanceRibbon
    input Real previous[2,3,3],anchor[3],face[3],gravity[3],pressure[3],clock,elapsed,phase;
    output Real next[2,3,3];
  protected
    constant Real segmentLength=.235/2 "Two segments preserve the 23.5 cm ribbon length";
    constant Real massPerArea(unit="kg/m2")=.034 "Light woven ribbon, assumed";
    constant Real exposedAreaRatio=.29 "Effective drag area over fabric area";
    Real air[3],direction[3],correction[3],dt,flutter,penetration,speed;
    Integer substeps;
  algorithm
    next:=previous;
    if face*face>.5 then
      air:=exposedAreaRatio/massPerArea*(pressure-min(0,pressure*face)*face);
      speed:=sqrt(air*air);
      air:=air*min(1,160/max(1e-8,speed));
      next[1,1,:]:=anchor;
      next[2,1,:]:=anchor;
      if elapsed<0 or elapsed>.24 then
        direction:=air+gravity;
        direction:=direction-min(0,direction*face)*face;
        direction:=direction/max(1e-8,sqrt(direction*direction));
        for i in 2:3 loop
          next[1,i,:]:=anchor+(i-1)*segmentLength*direction;
          next[2,i,:]:=next[1,i,:];
        end for;
      elseif elapsed>0 then
        substeps:=integer(ceil(elapsed*160));
        dt:=elapsed/substeps;
        for step in 1:39 loop
          if step<=substeps then
            for i in 2:3 loop
              direction:=(next[1,i,:]-next[2,i,:])*exp(-12*dt);
              next[2,i,:]:=next[1,i,:];
              flutter:=min(75,speed)*(.035+.019*i)*
                (sin(32*(clock-elapsed+step*dt)-1.4*i+phase)+.43*sin(49*(clock-elapsed+step*dt)+.7*i+phase));
              next[1,i,:]:=next[1,i,:]+direction+dt^2*(gravity+air+flutter*face);
            end for;
            for pass in 1:6 loop
              for i in 2:3 loop
                direction:=next[1,i,:]-next[1,i-1,:];
                correction:=(1-segmentLength/max(1e-8,sqrt(direction*direction)))*direction;
                if i>2 then
                  next[1,i-1,:]:=next[1,i-1,:]+.5*correction;
                  correction:=.5*correction;
                end if;
                next[1,i,:]:=next[1,i,:]-correction;
                penetration:=(next[1,i,:]-anchor)*face;
                next[1,i,:]:=next[1,i,:]-min(0,penetration)*face;
              end for;
            end for;
          end if;
        end for;
      end if;
    end if;
  end advanceRibbon;
equation
  for k in 1:12 loop
    ribbon[k,:,:,:]=advanceRibbon(prior[k,:,:,:],frame[k,1:3],frame[k,4:6],frame[k,7:9],frame[k,10:12],clock,elapsed,
      1.8*mod(k-1,6)+.7*div(k-1,6));
  end for;
end Telltales;
