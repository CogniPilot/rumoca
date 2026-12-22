within RumPakStd.Entities.Humanoid.Microduck;
model RangeTick
  input Real slant[64],gaussian[64];
  parameter Real rangeLimit=4;
  discrete output Real distanceMm[64](each start=0),zoneStatus[64](each start=255);
equation
  when sample(0,1/15) then
    (distanceMm,zoneStatus)=Perception.rangeFrame(slant,gaussian,rangeLimit);
  end when;
end RangeTick;
