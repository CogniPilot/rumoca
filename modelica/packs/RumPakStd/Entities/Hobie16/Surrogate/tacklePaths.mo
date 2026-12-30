within RumPakStd.Entities.Hobie16.Surrogate;
function tacklePaths "Reconstruct the catenaries on the same deck as the detailed rig"
  import Vessel=Rumoca.Marine.Sailing.Sailboat;
  input Real rotation[3,3],mainCar,jibCar,gooseneck[3],axes[3,3],elevation,clew[3],lengths[3];
  input Real height,worked;
  output Real mainsheet[2,3],jib[5,3],paths[3,9,3];
protected
  Real lead[3,3],span[3,3],paid[3],free[9,3],crown;
  constant Real density[3]={.076,.045,.045};
algorithm
  mainsheet[1,:]:={-1.4,mainCar,.52};
  mainsheet[2,:]:=gooseneck+axes*{-1.918*cos(elevation)-.085*sin(elevation),0,
    1.918*sin(elevation)-.085*cos(elevation)};
  lead[1,:]:=mainsheet[1,:];
  span[1,:]:=mainsheet[2,:]-lead[1,:];
  crown:=max(0,1-(jibCar/1.02)^2);
  jib[1,:]:=clew;
  paid:={max(.001,lengths[i]) for i in 1:3};
  for i in 1:2 loop
    lead[1+i,:]:={.425+.035*crown,(3-2*i)*jibCar,.52+.033*crown};
    span[1+i,:]:=clew-lead[1+i,:];
    if (3-2*i)*worked<0 then
      paid[1+i]:=max(paid[1+i],sqrt(span[1+i,:]*span[1+i,:])+.015);
    end if;
    jib[2*i,:]:=lead[1+i,:]-{.019,0,0};
    jib[2*i+1,:]:=lead[1+i,:]+{.019,0,0};
  end for;
  for i in 1:3 loop
    paid[i]:=min(paid[i],Vessel.drySheetSpan(lead[i,:],span[i,:],rotation[3,:],
      -rotation[3,:],height));
    free:=Rumoca.Marine.Sailing.hangingLine(span[i,:],rotation[3,:],paid[i],9);
    paths[i,:,:]:=Vessel.sheetDeckContact(free,lead[i,:],density[i],paid[i],sqrt(span[i,:]*span[i,:]));
  end for;
end tacklePaths;
