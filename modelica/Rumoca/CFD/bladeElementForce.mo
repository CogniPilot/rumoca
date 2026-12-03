within Rumoca.CFD;
function bladeElementForce "Sectional lift and drag force on a blade element"
  input Real fluidVelocity[3] "Fluid velocity relative to the moving blade, m/s";
  input Real spanDirection[3] "Oriented span, chosen so cross(span, flow) is positive lift";
  input Real area(unit="m2"),density(unit="kg/m3"),liftCoefficient,dragCoefficient;
  // The caller supplies section polars and the local induced velocity.
  output Real force[3](each unit="N");
protected
  Real span[3],sectionFlow[3],speed;
algorithm
  span:=spanDirection/max(1e-12,sqrt(spanDirection*spanDirection));
  sectionFlow:=fluidVelocity-span*(span*fluidVelocity);
  speed:=sqrt(sectionFlow*sectionFlow);
  force:=if span*span<.99 then zeros(3) else .5*density*area*speed*
    (dragCoefficient*sectionFlow+liftCoefficient*cross(span,sectionFlow));
end bladeElementForce;
