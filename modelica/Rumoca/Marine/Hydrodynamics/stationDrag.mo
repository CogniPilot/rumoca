within Rumoca.Marine.Hydrodynamics;
function stationDrag "Correction to uniform-current drag from equal-area hull patches"
  input Real arm[:,3] "Station offsets from the body datum in body coordinates, m";
  input Real samples[size(arm,1),4], center[4] "Validity flag followed by the world-frame water velocity, m/s";
  input Real worldToBody[3,3] "Rotation from world to body coordinates";
  input Real relativeVelocity[3], omega[3], wet, quadratic[3], linear;
  output Real wrench[6] "Correction in body coordinates: force (N) and moment (N.m) about the datum";
protected
  Real baseline[3], local[3], force[3];
algorithm
  wrench:=zeros(6);
  if wet>0 and center[1]>.5 then
    for i in 1:size(arm,1) loop
      if samples[i,1]>.5 then
        baseline:=relativeVelocity+cross(omega,arm[i,:]);
        local:=baseline-worldToBody*(samples[i,2:4]-center[2:4]);
        // Subtract the same patch at the center current. Uniform-flow hull
        // drag and angular damping are already included in the vehicle plant.
        force:=(wet/size(arm,1))*(linear*(baseline-local)+quadratic.*(baseline.*abs(baseline)-local.*abs(local)));
        wrench[1:3]:=wrench[1:3]+force;
        wrench[4:6]:=wrench[4:6]+cross(arm[i,:],force);
      end if;
    end for;
  end if;
end stationDrag;
