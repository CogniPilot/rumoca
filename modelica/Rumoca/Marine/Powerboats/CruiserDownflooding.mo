within Rumoca.Marine.Powerboats;
model CruiserDownflooding "Green water on a bow lounge and self-bailing cockpit, draining through an open companionway"
  parameter Real bowArea=1.6,cockpitArea=3.2 "Estimated unobstructed floor areas [m2]";
  parameter Real passageWidth=.406,cabinWidth=.60,cabinSill=.04 "Clear openings and raised sill [m]";
  parameter Real scupperArea=.003 "Combined effective drain area per deck [m2]";
  input Real outside[2,3] "Port and starboard sea heights above hull origin at aft, mid and bow strips [m]";
  input Real up[3] "Vertical direction in hull axes";
  input Real cabinRoom[2] "Unfilled volume in each forward bay [m3]";
  input Real cabinLevel[2] "Forward interior water heights in hull axes [m]";
  output Real bow(start=0,fixed=true),cockpit(start=0,fixed=true) "Retained volumes [m3]";
  output Real boarded,overboard,intoCabin[2] "Exterior and internal flows [m3/s]";
protected
  constant Real g=9.80665;
  Real capture,lowRim,bowDepth,deckDepth,flowAft,head,inBow,inDeck,bowDrain,deckDrain;
  Real free[2];
  function overflow "Rectangular free overfall, SI units"
    input Real width,depth;
    output Real rate;
  algorithm
    rate:=.42*width*sqrt(2*9.80665)*max(0,depth)^1.5;
  end overflow;
equation
  // Paired rim samples follow the cruiser loft. The stern door is lower than the sides.
  capture=noEvent(max(0,min(1,up[3]/.25)));
  bowDepth=max(0,bow)/bowArea;
  deckDepth=max(0,cockpit)/cockpitArea;
  inBow=capture*sum(overflow(.70,outside[h,3]-up*{4.30,(3-2*h)*.83,1.27}) for h in 1:2)
    *noEvent(max(0,min(1,(.25-bowDepth)/.05)));
  inDeck=capture*sum(overflow(.48,outside[h,1]-up*{-3.255,(3-2*h)*1.14,.80})+
    overflow(.95,outside[h,2]-up*{-.845,(3-2*h)*1.60,.94}) for h in 1:2)
    *noEvent(max(0,min(1,(.42-deckDepth)/.05)));
  // The port walkthrough drops two steps to the cockpit. A flooded cockpit
  // backs up the passage. Emptying over a low rail remains possible on heel.
  flowAft=capture*overflow(passageWidth,bowDepth-max(0,deckDepth-.30));
  lowRim=max(0,.42*up[3]-1.1*abs(up[2]));
  bowDrain=.62*scupperArea*sqrt(2*g*max(0,bowDepth-max(0,.5*sum(outside[:,3])-up*{4.30,0,1.02})))+
    overflow(1.4,bowDepth-max(0,.25*up[3]-.7*abs(up[2])));
  deckDrain=.62*scupperArea*sqrt(2*g*max(0,deckDepth-max(0,.5*sum(outside[:,1])-up*{-3.255,0,.55})))+
    overflow(1.8,deckDepth-lowRim);
  head=deckDepth-cabinSill-max(0,.5*sum(cabinLevel)-.55-cabinSill);
  for h in 1:2 loop
    free[h]=max(0,min(1,cabinRoom[h]/.025));
    intoCabin[h]=capture*overflow(cabinWidth,head)*free[h]/max(1,sum(free));
  end for;
  der(bow)=inBow-flowAft-bowDrain;
  der(cockpit)=inDeck+flowAft-deckDrain-sum(intoCabin);
  boarded=inBow+inDeck;
  overboard=bowDrain+deckDrain;
  annotation(Documentation(info="<html><p>Reduced-order, vented reservoirs with the bow walkthrough and cabin door open and engine hatch shut. The 2025 Sundancer 320 brochure lists these closures and a self-bailing cockpit. Walkthrough width and step drop follow the 2019 BoatTEST walkthrough. Floor areas, flow coefficients, sill and drain dimensions are estimates. No assumption of certified watertight subdivision. No resolved sloshing.</p></html>"));
end CruiserDownflooding;
