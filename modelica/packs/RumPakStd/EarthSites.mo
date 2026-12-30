within RumPakStd;
model EarthSites "Weather and clock origins. Fictional layouts use representative locations."
  constant Rumoca.Weather.Site purdue(world="RumPakStd.Worlds.PurdueAirport.World",groundLights="lafayette",
    timeZone="America/Indiana/Indianapolis",
    latitude=Worlds.PurdueAirport.Layout.latitude,longitude=Worlds.PurdueAirport.Layout.longitude,
    altitudeDatum=Worlds.PurdueAirport.Layout.elevation,
    east=4.0,north=1.0);
  constant Rumoca.Weather.Site park(world="RumPakStd.Worlds.McAllisterPark.World",
    timeZone="America/Indiana/Indianapolis",
    latitude=Worlds.McAllisterPark.Layout.latitude,longitude=Worlds.McAllisterPark.Layout.longitude);
  constant Rumoca.Weather.Site farm(world="RumPakStd.Worlds.Farm.World",
    timeZone="America/Indiana/Indianapolis",
    latitude=Worlds.McAllisterPark.Layout.latitude,longitude=Worlds.McAllisterPark.Layout.longitude);
  constant Rumoca.Weather.Site ocean(world="RumPakStd.Worlds.Ocean.World",
    timeZone="America/New_York",
    latitude=42.0,longitude=-67.0,east=4.7766,north=1.9106,gustiness=0.0);
  constant Rumoca.Weather.Site coast(world="RumPakStd.Worlds.CoastalDrive.World",
    timeZone="America/New_York",
    latitude=42.0,longitude=-67.0);
  constant Rumoca.Weather.Site junction(world="RumPakStd.Worlds.City.World",groundLights="city",
    timeZone="America/Indiana/Indianapolis",
    latitude=39.7684,longitude=-86.1581,east=2.5,north=3.5);
  constant Rumoca.Weather.Site plain(world="RumPakStd.Worlds.Empty.World",
    timeZone="UTC",
    latitude=0.0,longitude=0.0,cover=0.0);
end EarthSites;
