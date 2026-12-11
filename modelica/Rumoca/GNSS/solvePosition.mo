within Rumoca.GNSS;
function solvePosition "Fit ENU antenna position and receiver clock to corrected GPS pseudoranges"
  input Real measurements[:,5] "Rows issued by navigationObservation";
  input Real initialEnu[3](each unit="m");
  input Real initialClock(unit="s") = 0;
  output GpsFix fix;
protected
  Real state[4],normal[4,4],rhs[4,1],correction[4,1];
  Real displacement[3],gradient[4],range,residual,weight,sumWeight,sumSquares;
  Boolean accepted;
  Integer used;
algorithm
  state := cat(1,initialEnu,{lightSpeed*initialClock});
  accepted := true;
  used := 0;
  sumWeight := 0;
  sumSquares := 0;
  for iteration in 1:7 loop
    if accepted then
      normal := zeros(4,4);
      rhs := zeros(4,1);
      sumWeight := 0;
      sumSquares := 0;
      used := 0;
      for i in 1:size(measurements,1) loop
        weight := measurements[i,5];
        if weight > 0 then
          displacement := state[1:3]-measurements[i,1:3];
          range := sqrt(displacement*displacement);
          gradient := cat(1,displacement/range,{1});
          residual := measurements[i,4]-range-state[4];
          normal := normal+weight*outerProduct(gradient,gradient);
          rhs[:,1] := rhs[:,1]+weight*gradient*residual;
          used := used+1;
          sumWeight := sumWeight+weight;
          sumSquares := sumSquares+weight*residual^2;
        end if;
      end for;
      if used < 4 then
        accepted := false;
      elseif iteration < 7 then
        (correction,accepted) := Rumoca.LinearAlgebra.solveSPD(normal,rhs,1e-9);
        if accepted then
          state := state+correction[:,1];
        end if;
      end if;
    end if;
  end for;
  fix := GpsFix(accepted,if accepted then state[1:3] else initialEnu,
    if accepted then state[4]/lightSpeed else initialClock,used,
    if accepted then sqrt(sumSquares/sumWeight) else 0);
end solvePosition;
