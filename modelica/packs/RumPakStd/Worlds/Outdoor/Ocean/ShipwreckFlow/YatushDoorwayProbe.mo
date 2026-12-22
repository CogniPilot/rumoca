within RumPakStd.Worlds.Outdoor.Ocean.ShipwreckFlow;
model YatushDoorwayProbe "Continuity check on two neighbouring cells cut from the snapped cabin mesh"
  function check
    input Real prescribed;
    output Real passageFlux;
  protected
    // Original one-based volume cell IDs 246832 and 246831. Coordinates in survey ENU metres.
    Integer owner[11]={2,2,1,2,1,2,1,2,1,2,1},neighbour[11]={0,1,0,0,0,0,0,0,0,0,0};
    Integer first[12]={1,5,9,13,17,21,25,29,33,37,41,45},corners[44]={1,2,3,4,5,6,7,8,9,10,11,12,4,5,8,1,5,9,12,8,3,2,7,6,6,7,11,10,3,6,5,4,6,10,9,5,1,8,7,2,8,12,11,7};
    Integer patch[11]={4,0,3,1,1,2,2,2,2,2,2};
    Real points[12,3]={{-0.5639218005183009,-1.6356852057117828,1.606872668118657},
      {-0.5625,-1.5625,1.625},
      {-0.5660125197311239,-1.5876702947104766,1.5504528387440766},
      {-0.5607159488450468,-1.612796439296968,1.5684018550882186},
      {-0.49883857306255525,-1.619687509184716,1.5673167156046206},
      {-0.5,-1.5625,1.5625},
      {-0.5,-1.5625,1.625},
      {-0.5024324344931071,-1.6445036726722453,1.5963570208955213},
      {-0.4375780500144171,-1.6252950695600288,1.5622459381267233},
      {-0.4375,-1.5625,1.5625},
      {-0.4375,-1.5625,1.625},
      {-0.44022364741030934,-1.642779376893646,1.6033784568761156}};
    Real area[11,3],patchVelocity[4,3]=zeros(4,3),u[2,3],q[11],residual,cfl;
    Integer iterations;
  algorithm
    area:=Rumoca.CFD.FiniteVolume.geometry(2,owner,neighbour,first,corners,points);
    patchVelocity[3,:]:=-prescribed*area[3,:]/(area[3,:]*area[3,:]);
    patchVelocity[4,:]:=prescribed*area[1,:]/(area[1,:]*area[1,:]);
    (u,q,residual,cfl,iterations):=Rumoca.CFD.FiniteVolume.fixedBoundaryFlow(2,owner,neighbour,first,corners,
      points,patch,{true,false,false,false},patchVelocity,1.1e-6,zeros(3),0.001,1e-12,1,20,1,2,8);
    for f in 1:11 loop
      assert(patch[f]<>1 or q[f]==0,"Water crossed a stationary wall");
    end for;
    passageFlux:=abs(q[2]);
    assert(abs(passageFlux-prescribed)<1e-12 and residual<1e-12,"Unbalanced doorway submesh flux");
  end check;
  output Real flux=check(1e-4*(1+time));
end YatushDoorwayProbe;
