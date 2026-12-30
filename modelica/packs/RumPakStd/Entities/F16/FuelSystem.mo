within RumPakStd.Entities.F16;
model FuelSystem "Single usable internal tank with estimated thrust-specific consumption"
  parameter Real capacity(unit="kg",min=1)=7000*0.45359237;
  parameter Real initialFraction(min=0,max=1)=0.5;
  parameter Real idleFlow(unit="kg/s",min=0)=0.09;
  parameter Real dryConsumption(min=0)=0.8 "Estimated lb of fuel per hour per lbf";
  parameter Real wetConsumption(min=0)=2.0 "Estimated lb of fuel per hour per lbf at full augmentation";
  parameter Real servicePeriod(unit="s",min=1e-6)=0.1;
  input Real enable;
  input Real leak(min=0,max=1)=0 "Optional game fuel loss fraction";
  input Real serviceRequest=0 "Number of fuel selector presses";
  input Real parked=0 "Stopped on the wheels with brakes applied";
  input Real power "Measured engine power, percent";
  input Real altitude(unit="m");
  input Real mach;
  output Real remaining(unit="kg",min=0);
  output Real burnRate(unit="kg/s",min=0);
  output Real available "Engine commanded on and fuel available";
protected
  discrete Real request(start=0,fixed=true);
  discrete Real loaded(unit="kg",start=capacity*initialFraction,fixed=true);
  Real consumed(unit="kg",start=0,fixed=true);
  Real inventory(unit="kg")=loaded-consumed;
  Real augmentation=min(1,max(0,(power-50)/50));
  Real consumption=dryConsumption+(wetConsumption-dryConsumption)*augmentation;
  Real thrustPounds=max(0,Dynamics.thrust(min(100,max(0,power)),altitude/metresPerFoot,mach));
equation
  remaining=max(0,inventory);
  available=if enable>0.5 and inventory>0 then 1 else 0;
  burnRate=available*max(idleFlow,thrustPounds*consumption*0.45359237/3600)+
    noEvent(if inventory>0 then 4*leak else 0);
  der(consumed)=burnRate;
  when sample(servicePeriod,servicePeriod) then
    request=serviceRequest;
    loaded=if request>pre(request) and parked>0.5 and enable<0.5 then
      consumed+(if pre(loaded)-consumed>0.75*capacity then 0.5*capacity else capacity)
      else pre(loaded);
  end when;
  annotation(Documentation(info="<html><p>Educational estimate using the existing thrust table, an idle flow floor and a blend of generic dry and augmented specific consumption. The inventory represents usable internal fuel. This model omits plumbing, external stores and fuel transfer.</p></html>"));
end FuelSystem;
