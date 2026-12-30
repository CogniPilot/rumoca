within RumPakStd;
model ExteriorLights "Deployed lamp optics. Distances and intensities are visual estimates."
  constant Rumoca.Rendering.Lens port(
    entity="RumPakStd.Entities.F16.F16",lens="Navigation lens Left",power="navigationLight",
    color="ff2920",diameter=0.46);
  constant Rumoca.Rendering.Lens starboard(
    entity="RumPakStd.Entities.F16.F16",lens="Navigation lens Right",power="navigationLight",
    color="29ff71",diameter=0.46);
  constant Rumoca.Rendering.Lens inletPort(
    entity="RumPakStd.Entities.F16.F16",lens="InletPositionLeft",power="recognitionLight",
    alternate="navigationLight",color="ff2920");
  constant Rumoca.Rendering.Lens inletStarboard(
    entity="RumPakStd.Entities.F16.F16",lens="InletPositionRight",power="recognitionLight",
    alternate="navigationLight",color="29ff71");
  constant Rumoca.Rendering.Lens tail(
    entity="RumPakStd.Entities.F16.F16",lens="TailPosition",power="navigationLight",
    color="f5f7ff",diameter=0.35);
  constant Rumoca.Rendering.Lens strobe(
    entity="RumPakStd.Entities.F16.F16",lens="TailStrobe",power="strobeLight",
    color="f5f9ff",diameter=1.12,lift=0.045,emission=7.0,opacity=0.95);
  constant Rumoca.Rendering.Beam approach(
    entity="RumPakStd.Entities.F16.F16",lens="LandingLamp",power="landingLight",
    color="fff2d8",forward=3.292,left=-0.296,up=-1.351,
    dip=0.038,angle=0.142,core=0.062,distance=260.0,intensity=124000.0);
  constant Rumoca.Rendering.Beam taxi(
    entity="RumPakStd.Entities.F16.F16",lens="TaxiLamp",power="taxiLight",
    color="ffe8ca",forward=3.292,left=-0.348,up=-1.595,
    dip=0.102,angle=0.295,core=0.084,distance=100.0,intensity=5800.0);
  // Two broad lobes approximate the extended luminous region behind the nozzle.
  constant Rumoca.Rendering.Beam reheat(
    entity="RumPakStd.Entities.F16.F16",lens="",power="afterburner",
    color="ffbb81",forward=-7.985,left=0.0,up=-0.11,
    dip=0.16,angle=3.13,core=2.8,distance=10.0,intensity=84.0);
  constant Rumoca.Rendering.Beam wake(
    entity="RumPakStd.Entities.F16.F16",lens="",power="afterburner",
    color="ffaf70",forward=-10.55,left=0.0,up=-0.11,
    dip=1.44,angle=2.9,core=1.62,distance=16.0,intensity=57.0);
  constant Rumoca.Rendering.Beam bridge(
    entity="RumPakStd.Entities.SeaRaySundancer320.Plant",lens="",power="searchPower",
    panOutput="lampYaw",tiltOutput="lampElevation",color="fff2da",forward=2.2,left=0.0,up=2.98,
    dip=0.068,angle=0.159,core=0.063,distance=190.0,intensity=64500.0);
  constant Rumoca.Rendering.Beam stern(
    entity="RumPakStd.Entities.SeaRaySundancer320.Plant",lens="",power="sternPower",
    color="6dceff",forward=-3.91,left=0.0,up=-0.18,azimuth=3.14159265,
    dip=0.37,angle=1.04,core=0.68,distance=21.0,intensity=550.0);
  constant Rumoca.Rendering.Beam console(
    entity="RumPakStd.Entities.BostonWhaler190.Plant",lens="",power="searchPower",
    panOutput="lampYaw",tiltOutput="lampElevation",color="fff2da",forward=1.25,left=0.0,up=1.68,
    dip=0.068,angle=0.16,core=0.07,distance=130.0,intensity=34000.0);
  constant Rumoca.Rendering.Beam transom(
    entity="RumPakStd.Entities.BostonWhaler190.Plant",lens="",power="sternPower",
    color="79cfff",forward=-2.61,left=0.0,up=-0.18,azimuth=3.14159265,
    dip=0.37,angle=1.04,core=0.68,distance=16.0,intensity=390.0);
  constant Rumoca.Rendering.Beam surveyPort(
    entity="RumPakStd.Entities.Piccard.Plant",lens="",power="surveyPower",
    color="e5f5ff",forward=0.239,left=0.181,up=0.064,azimuth=0.143,
    dip=0.18,angle=0.68,core=0.34,distance=16.0,intensity=213.0);
  constant Rumoca.Rendering.Beam surveyStarboard(
    entity="RumPakStd.Entities.Piccard.Plant",lens="",power="surveyPower",
    color="e5f5ff",forward=0.239,left=-0.181,up=0.064,azimuth=-0.143,
    dip=0.18,angle=0.68,core=0.34,distance=16.0,intensity=213.0);
end ExteriorLights;
