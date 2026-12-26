within RumPakStd.Worlds.IihrWaveBasin;
model Basin "Still-water test section for a visiting platform"
  parameter Modelica.Units.SI.Length depth(min=Modelica.Constants.small)=defaultDepth;
  extends Rumoca.Simulation.Robotics.UniformWorld(final floorHeight=-depth,final waterHeight=0);
end Basin;
