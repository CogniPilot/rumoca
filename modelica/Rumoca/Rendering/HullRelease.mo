within Rumoca.Rendering;
model HullRelease "Bow sheets, spray jets and the two skin-friction trails in ENU"
  import Patch=Rumoca.Marine.Environment.BowWavePatch;
  input Real east,north,heading,forward,lateral,sources[14,6],singleBow;
  output Real basis[4],streamData[4],bow[2,4],stern[2,4],jets[4,6];
protected
  Real entry[2,6],slip,area[2],speed;
equation
  basis={east,north,cos(heading),sin(heading)};
  speed=max(0,forward);
  slip=max(-.3,min(.3,lateral/max(.6,speed)));
  entry=Patch.bowEntries({speed,lateral},sources,1,singleBow);
  jets=Patch.sprayAtShoulder(entry,speed,slip,singleBow);
  streamData={speed,lateral,slip,max(entry[1,5],entry[2,5])};
  for h in 1:2 loop
    bow[h,:]=entry[h,1:4];
    area[h]=sum(abs(sources[7*(h-1)+i,3]) for i in 1:7)/max(.2,2*speed);
    stern[h,:]={east+sources[7*h-6,1]*basis[3]-sources[7*h-6,2]*basis[4],
      north+sources[7*h-6,1]*basis[4]+sources[7*h-6,2]*basis[3],
      min(1,max(0,(speed-.15)/3.6))*min(1,area[h]/.028),entry[h,5]};
  end for;
end HullRelease;
