within Rumoca.Systems.GroundVehicle.Defender110;
model System "World-coupled Defender110"
  extends Rumoca.Simulation.PartialSystem(final nSites=4);
  parameter Real stepTime(unit="s",min=Modelica.Constants.small)=.02;
  parameter Real initialState[21]=zeros(21);
  discrete Real held[21](start=initialState,each fixed=true);
  Plant plant(previous=held,ground=terrain,dt=stepTime,roof=zeros(3),drive=0,brake=0,steering=0,boost=0);
equation
  when sample(stepTime,stepTime) then
    held=pre(plant.state);
  end when;
  sites=plant.wheelsENU;
end System;
