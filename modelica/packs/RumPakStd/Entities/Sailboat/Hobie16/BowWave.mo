within RumPakStd.Entities.Sailboat.Hobie16;
function BowWave "Twin fine-bow sources and the four overturning shoulders of a Hobie 16"
  import Patch=Rumoca.Marine.Environment.BowWavePatch;
  input Real velocity[2],strips[12,3],stations[7],beam[7],crossWind;
  output Real sources[14,6] "Line sources for the local free surface and nearby floating bodies";
  output Real profile[4,25,4] "Port and starboard shoulders of each pontoon";
protected
  Real width,spread2,entries[2,6],lift;
  Integer hull;
algorithm
  sources:=Patch.hullSources(velocity,strips,stations,beam,separatedStern=true);
  // Above unit transverse Froude number a thin jet carries head outboard.
  // Spread the potential over its travel during a fraction of the gravity
  // time across a half beam. Preserve volume flux and entry moments.
  width:=max(beam);
  spread2:=.20*width/9.80665*max(0,(.34*max(0,velocity[1]))^2-9.80665*width);
  for i in 1:14 loop
    sources[i,4]:=sources[i,4]+spread2;
  end for;
  entries:=Patch.bowEntries(velocity,sources,1,0);
  profile:=zeros(4,25,4);
  for i in 1:4 loop
    hull:=if i<=2 then 1 else 2;
    if entries[hull,4]>0 then
      lift:=min(3.5,.95*entries[hull,6]);
      profile[i,:,:]:=Patch.sheetProfile(velocity[1],lift,(1-2*mod(i-1,2))*crossWind,true);
    end if;
  end for;
end BowWave;
