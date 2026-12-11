within Rumoca.GNSS;
function l1Correlation "Complex correlator with an ideal GPS L1 C/A chip envelope"
  input Real paths[:,6] "Rows issued by traceL1Paths";
  input Real codeOffset(unit="m");
  output Real iq[2] "In-phase and quadrature amplitude relative to unobstructed reception";
protected
  constant Real chipLength(unit="m") = lightSpeed/1.023e6;
  Real weight;
algorithm
  iq := zeros(2);
  for i in 1:size(paths,1) loop
    if paths[i,2] > 0 then
      weight := paths[i,2]*max(0,1-abs(codeOffset-paths[i,1])/chipLength);
      iq := iq+weight*{cos(paths[i,3]),sin(paths[i,3])};
    end if;
  end for;
end l1Correlation;
