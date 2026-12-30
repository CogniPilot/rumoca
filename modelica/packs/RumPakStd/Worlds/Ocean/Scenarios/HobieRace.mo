within RumPakStd.Worlds.Ocean.Scenarios;
model HobieRace "A local Hobie 16 with shared wind, water and race physics"
  extends Race;
  // Every sampled clock here is a multiple of 0.1 s, so a host may step across the 100 ms water boundary in one call.
  parameter Integer waterBoundaryTicks=10 "The water boundary in 10 ms host ticks";
equation
  sailLandingWrench=zeros(6);
  committeeLandingWrench=zeros(6);
  windProbe={boat.east,boat.north};
end HobieRace;
