within Rumoca.Simulation;
partial model PartialSystem "World-facing interface of a catalog system"
  parameter Integer nSites(min=1)=1 "Number of sites requested by this platform";
  output Real sites[nSites,3](each unit="m") "Positions of the platform's sampling stations in ENU";
  input Real air[nSites,3](each unit="m/s"),water[nSites,3](each unit="m/s");
  input Real surface[nSites](each unit="m"),terrain[nSites](each unit="m");
end PartialSystem;
