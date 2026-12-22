within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
function gangwayReach "Horizontal projection of the hinged gangway [m]"
  input Real deck;
  output Real reach;
algorithm
  reach:=sqrt(max(1,6.45^2-(deck-.84)^2));
end gangwayReach;
