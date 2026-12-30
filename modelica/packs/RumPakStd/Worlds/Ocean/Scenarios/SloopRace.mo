within RumPakStd.Worlds.Ocean.Scenarios;
model SloopRace "A local pilothouse sloop with shared wind, water and race physics"
  extends Race(final hobie=false);
equation
  sailLandingWrench=zeros(6);
  committeeLandingWrench=zeros(6);
  windProbe={boat.east,boat.north};
end SloopRace;
