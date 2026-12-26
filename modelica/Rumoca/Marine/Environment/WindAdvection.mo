within Rumoca.Marine.Environment;
partial model WindAdvection "Shared transport and gust footprints for the sea and airborne probes"
  constant Integer n=48;
  parameter Real period=288,dt=.25,seed=1;
  input Real meanEast,meanNorth,east,north;
  input Real phaseOffset=0 "Room phase minus local simulation time [s]";
  input Real advectionAnchor[5]=zeros(5) "Phase advance [s], peer east/north travel and local east/north travel at receipt [m]";
  output Real gustEast,gustNorth "Room-aligned advection distances [m]";
  Real weatherTime;
  Real travelE(start=0,fixed=true),travelN(start=0,fixed=true);
  input Real droneEast,droneNorth;
  Real boatWind[3];
  function gustCell "Wind vector and roughness for one independent grid cell"
    input Real eastOffset[8],northOffset[8],previous,speed,direction,c,s,meanShift,width[8],lengths[8],turn[8],gain[8],t,rise,fall;
    output Real cell[3];
  protected
    Real amplitude,shift,ex,ny,along,across,w,theta,u,relax;
  algorithm
    amplitude:=.975;shift:=meanShift;
    for g in 1:8 loop
      ex:=eastOffset[g];
      ny:=northOffset[g];
      along:=ex*c+ny*s;across:=-ex*s+ny*c;
      // Compact smooth footprint, with zero slope at the perimeter.
      w:=max(0,1-(along/lengths[g])^2-(across/width[g])^2)^3;
      amplitude:=amplitude+gain[g]*w;shift:=shift+turn[g]*w;
    end for;
    theta:=direction+shift;u:=speed*amplitude;
    cell[1]:=u*cos(theta);cell[2]:=u*sin(theta);
    relax:=if u>previous then rise else fall;
    cell[3]:=if t<.01 then u else previous+relax*(u-previous);
  end gustCell;
  function gustPattern "The eight advected gusts at one sample instant"
    input Real baseE,baseN,travelE,travelN,t,seed,period;
    output Real speed,direction,c,s,meanShift;
    output Real cx[8],cy[8],width[8],lengths[8],turn[8],gain[8];
  protected
    Real anchorE,anchorN,along,across,hand;
    Integer member,groupIndex;
    // A broad gust, two offset lobes and a trailing lull travel together.
    constant Real alongOffset[4]={0,-.135,.128,-.24},crossOffset[4]={0,.048,.029,-.125};
    constant Real halfLength[4]={.29,.183,.168,.254},halfWidth[4]={.185,.123,.139,.198};
    constant Real peak[4]={.27,.20,.17,-.23};
  algorithm
    speed:=sqrt(baseE^2+baseN^2);direction:=atan2(baseN,baseE);
    c:=cos(direction);s:=sin(direction);
    meanShift:=.12*sin(t/37+seed)+.075*sin(t/21+.3*seed);
    for g in 1:8 loop
      member:=1+mod(g-1,4);groupIndex:=div(g-1,4);hand:=1-2*groupIndex;
      anchorE:=travelE+period*(.09+.46*groupIndex+.07*sin(seed+groupIndex));
      anchorN:=travelN+period*(.16+.42*groupIndex+.05*cos(seed-groupIndex));
      along:=period*(alongOffset[member]+.018*sin(t/39+g+seed));
      across:=period*hand*(crossOffset[member]+.026*cos(.031*t+.9*g+seed));
      cx[g]:=anchorE+along*c-across*s;cy[g]:=anchorN+along*s+across*c;
      width[g]:=period*halfWidth[member]*(1+.15*sin(t/46+g));
      lengths[g]:=period*halfLength[member]*(1+.12*cos(t/53+g));
      turn[g]:=.17*hand*cos(.7*member+seed);
      gain[g]:=peak[member]*(.9+.1*sin(t/34+g+seed));
    end for;
  end gustPattern;
  function offset "Nearest signed displacement on a periodic axis"
    input Real position,center,period;
    output Real delta;
  algorithm
    delta:=mod(position-center+period/2,period)-period/2;
  end offset;
equation
  weatherTime=time+phaseOffset;
  gustEast=travelE+advectionAnchor[2]-advectionAnchor[4]+.74*meanEast*advectionAnchor[1];
  gustNorth=travelN+advectionAnchor[3]-advectionAnchor[5]+.74*meanNorth*advectionAnchor[1];
  der(travelE)=.74*meanEast;der(travelN)=.74*meanNorth;
end WindAdvection;
