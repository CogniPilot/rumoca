within Rumoca.Tests;
model CruiserDownfloodingTests "Bow overtopping, capacity limits, drainage and conservation"
  Real wave;
  Rumoca.Marine.Powerboats.CruiserDownflooding deck(
    up={0,0,1},outside=[0,0,wave;0,0,wave],cabinRoom={0,1},cabinLevel={-.65,-.65});
  Real net(start=0,fixed=true),cabin(start=0,fixed=true);
equation
  wave=if time<1 then 1.26 elseif time<2 then 1.68 else 0;
  der(net)=deck.boarded-deck.overboard;
  der(cabin)=sum(deck.intoCabin);
  assert(time>=1 or deck.boarded==0,"Water below the bow rim cannot board");
  assert(deck.intoCabin[1]==0,"A full bay cannot accept water");
  assert(time<6 or cabin>.01,"Boarding water must reach the open cabin");
  assert(time<6 or deck.overboard>0,"The cockpit must also drain");
  assert(abs(net-deck.bow-deck.cockpit-cabin)<1e-6,"All incoming water must be retained or discharged");
  annotation(experiment(StopTime=12,Interval=.01));
end CruiserDownfloodingTests;
