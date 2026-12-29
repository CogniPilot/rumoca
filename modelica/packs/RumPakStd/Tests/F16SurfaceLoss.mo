within RumPakStd.Tests;
model F16SurfaceLoss "A lost panel loses its contact radii and reactions on the same event"
  import F16=RumPakStd.Entities.F16;
  constant Integer n=F16.Rig.airframeProbeCount;
  constant Real intact=540000*0.01*sum(F16.AirframeContact.contactShare);
  constant Real wing=540000*0.01*sum(F16.AirframeContact.contactShare[{4,16,26,28}]);
  constant Real tail=540000*0.01*sum(F16.AirframeContact.contactShare[{7,22,23}]);
  Real loss[5]={if time<0.1 then 0.99 else 1,0,0,0,if time<0.2 then 0 else 1};
  F16.AirframeContact shell(
    surfaceLoss=loss,position=zeros(3),orientation={1,0,0,0},
    velocity=zeros(3),spin=zeros(3),
    terrain=F16.AirframeContact.centres[:,3]-F16.AirframeContact.radii+fill(0.01,n));
  Real left=sum(shell.probeRadius[{4,16,26,28}]);
  Real right=sum(shell.probeRadius[{5,17,27,29}]);
  Real fin=sum(shell.probeRadius[{7,22,23}]);
  Real support=-shell.wrench[3];
equation
  when initial() then
    assert(abs(left-right)<1e-8 and left>0 and fin>0 and abs(support-intact)<1e-6,
     "A damaged, attached wing still contacts the surface");
  end when;
  when time>=0.1 then
    assert(left<1e-8 and right>0 and fin>0 and abs(support-(intact-wing))<1e-6,
      "Left wing contacts must disappear together without disturbing the fin or right wing");
  end when;
  when time>=0.2 then
    assert(left<1e-8 and right>0 and fin<1e-8 and shell.probeRadius[1]>0
      and abs(support-(intact-wing-tail))<1e-6,
      "Fin loss removes its entire support and keeps the fuselage attached");
  end when;
  annotation(experiment(StopTime=0.3,Interval=0.01));
end F16SurfaceLoss;
