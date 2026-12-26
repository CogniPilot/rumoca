within RumPakStd.Entities.Piccard;
model Tank "Floodable piston tank, positive stroke admits seawater"
  import rho = Rumoca.Marine.Environment.seaDensity;
  parameter Real capacity=0.0008, maxFlow=0.000028, stallPressure=300000;
  input Real target, pressure;
  Real volume(stateSelect=StateSelect.always,start=Rumoca.Marine.Harbor.PortLift.piccardInitialTankVolume,fixed=true), pumpFlow(stateSelect=StateSelect.always,start=0,fixed=true), mass;
equation
  der(pumpFlow)=(max(-1,min(1,(target-volume)/0.00005))*maxFlow*(if target<volume then max(0,1-pressure/stallPressure) else 1)-pumpFlow)/0.18;
  der(volume)=if (volume<=0 and pumpFlow<0) or (volume>=capacity and pumpFlow>0) then 0 else pumpFlow;
  mass=rho*volume;
end Tank;
