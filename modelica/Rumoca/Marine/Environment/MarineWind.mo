within Rumoca.Marine.Environment;
model MarineWind "Advected gusts, directional shifts and short-wave response on a periodic 288 m patch"
  extends WindAdvection;
  output Real strikeBearing,strikeFlash,thunderArrival "Atmospheric signal at the observer";
  Real stormAge,stormRange,stormPhase;
  discrete output Real field[n,n,3](each start=0,each fixed=true) "East, north [m/s] and short-wave roughness proxy [m/s]";
  output Real droneWind[3];
  output Real localEast,localNorth;
  function fieldStep
    input Real prev[n,n,3],baseE,baseN,travelE,travelN,t,seed,period,dt;
    output Real tile[n,n,3];
  protected
    Real speed,direction,c,s,meanShift,coordinate;
    Real cx[8],cy[8],turn[8],gain[8],width[8],lengths[8],eastOffsets[n,8],northOffsets[n,8],rise,fall;
  algorithm
    (speed,direction,c,s,meanShift,cx,cy,width,lengths,turn,gain):=
      gustPattern(baseE,baseN,travelE,travelN,t,seed,period);
    // A periodic displacement along either axis is independent of the other.
    for i in 1:n loop
      coordinate:=(i-1)*period/n;
      for g in 1:8 loop
        eastOffsets[i,g]:=offset(coordinate,cx[g],period);
        northOffsets[i,g]:=offset(coordinate,cy[g],period);
      end for;
    end for;
    rise:=1-exp(-dt/1.4);
    fall:=1-exp(-dt/3.5);
    for j in 1:n loop
      for i in 1:n loop
        tile[j,i,:]:=gustCell(eastOffsets[i,:],northOffsets[j,:],prev[j,i,3],speed,direction,c,s,
          meanShift,width,lengths,turn,gain,t,rise,fall);
      end for;
    end for;
  end fieldStep;
  function sampleWind = Rumoca.Marine.Environment.sampleWind;
equation
  stormAge=mod(weatherTime,14);
  stormPhase=floor(weatherTime/14);
  strikeBearing=atan2(meanNorth,meanEast)+3.14159+.71*sin(stormPhase*13.58+seed);
  stormRange=850+550*(1+sin(7.13*stormPhase+seed));
  strikeFlash=if stormAge<.5 then 0 else exp(-13*(stormAge-.5))+
    (if stormAge<.71 then 0 else .65*exp(-18*(stormAge-.71)));
  thunderArrival=if stormAge>=.5+stormRange/343 then stormPhase else stormPhase-1;
  when sample(0,dt) then
    field=fieldStep(pre(field),meanEast,meanNorth,gustEast,gustNorth,weatherTime,seed,period,dt);
  end when;
  boatWind=sampleWind(field,east,north,period);
  localEast=boatWind[1];localNorth=boatWind[2];
  droneWind=sampleWind(field,droneEast,droneNorth,period);
end MarineWind;
