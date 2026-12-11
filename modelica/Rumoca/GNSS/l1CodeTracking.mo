within Rumoca.GNSS;
function l1CodeTracking "Estimate the local early-minus-late code tracking equilibrium"
  input Real paths[:,6] "Rows issued by traceL1Paths";
  input Real receiverSensitivity(min=0) = 1e-6 "Receiver threshold as a ratio of unobstructed power";
  input Real correlatorSpacing(min=0,max=1) = 0.5 "Early-to-late spacing in chips";
  output Boolean locked;
  output Real rangeBias(unit="m");
  output Real power;
  output Real phase(unit="rad");
protected
  constant Real chipLength(unit="m") = lightSpeed/1.023e6;
  Integer strongest;
  Integer numberPresent;
  Real halfSpacing,low,high,center;
  Real early[2],late[2],prompt[2];
  Boolean bracket;
algorithm
  locked := false;
  rangeBias := 0;
  power := 0;
  phase := 0;
  bracket := true;
  strongest := 0;
  numberPresent := 0;
  for i in 1:size(paths,1) loop
    if paths[i,2] > 0 then
      numberPresent := numberPresent+1;
      if strongest == 0 then
        strongest := i;
      elseif paths[i,2] > paths[strongest,2] then
        strongest := i;
      end if;
    end if;
  end for;
  if numberPresent == 0 then
    return;
  end if;
  if numberPresent == 1 then
    rangeBias := paths[strongest,1];
  else
    halfSpacing := correlatorSpacing*chipLength/2;
    low := paths[strongest,1]-chipLength/2;
    high := paths[strongest,1]+chipLength/2;
    early := l1Correlation(paths,low-halfSpacing);
    late := l1Correlation(paths,low+halfSpacing);
    bracket := early*early <= late*late;
    early := l1Correlation(paths,high-halfSpacing);
    late := l1Correlation(paths,high+halfSpacing);
    bracket := bracket and early*early >= late*late;
    if bracket then
      for iteration in 1:24 loop
        center := (low+high)/2;
        early := l1Correlation(paths,center-halfSpacing);
        late := l1Correlation(paths,center+halfSpacing);
        if early*early < late*late then
          low := center;
        else
          high := center;
        end if;
      end for;
      rangeBias := (low+high)/2;
    end if;
  end if;
  prompt := l1Correlation(paths,rangeBias);
  power := prompt*prompt;
  locked := bracket and power > receiverSensitivity;
  phase := if locked then Modelica.Math.atan2(prompt[2],prompt[1]) else 0;
end l1CodeTracking;
