within RumPakStd.Tests;
model MarinePhysicsTests "Check Fourier surface sampling, hydrostatic current and contact conventions"
  function checkSurvey "Height and derivative must choose the same face on a crease"
    output Boolean passed;
  protected
    Real z,gx,gy,n[3];
  algorithm
    (z,gx,gy):=Rumoca.Marine.Harbor.BedGrid.facet(1,3,10,7,.5,.5,2,4,1);
    assert(abs(z-4)+abs(gx-1)+abs(gy-1)<1e-9,"The NE diagonal uses the southeast face");
    (z,gx,gy):=Rumoca.Marine.Harbor.BedGrid.facet(1,3,10,7,.5,.5,2,4,0);
    assert(abs(z-6.5)+abs(gx-1)+abs(gy-2.25)<1e-9,"The NW diagonal uses the southwest face");
    (z,n):=Rumoca.Marine.Harbor.Bathymetry.plane(-30,-30);
    assert(abs(z+48.513)<1e-9,"The chart and the contact model must agree on the abyss depth");
    (z,n):=Rumoca.Marine.Sailing.Shore.shelfPlane(.2,.3);
    assert(abs(z-Rumoca.Marine.Sailing.Shore.seabed(60.2,56.3))<1e-9,"Island contact height");
    passed:=true;
  end checkSurvey;

  function checkBowWaves "A breaking shoulder carries the high-speed jet outboard without a point spike"
    output Boolean passed;
  protected
    constant Real stations[7]={-2.52,-1.9,-.9,.15,1.12,1.95,2.52};
    constant Real widths[7]={.09,.156,.185,.184,.155,.093,.009};
    constant Real volume[2,6]=[.006,.030,.042,.037,.024,.006;0,0,0,0,0,0];
    Real strips[12,3],sources[14,6],linear[14,6],profile[4,25,4],head;
    Real calm[12,4],wind[12,4],later[12,4];
  algorithm
    strips:=Rumoca.Marine.Environment.hullSource(0,0,0,0,0,stations,1.02,volume);
    (sources,profile):=Entities.Hobie16.BowWave({11,0},strips,stations,widths,5);
    linear:=Rumoca.Marine.Environment.BowWavePatch.hullSources({11,0},strips,stations,widths,true);
    head:=Rumoca.Marine.Environment.BowWavePatch.potentialHead(2.5,1,{11,0},sources);
    assert(head>0 and head<.25 and max(abs(sources[:,3]-linear[:,3]))<1e-9,
      "Breaking must spread the bow pressure while retaining displaced flux");
    assert(profile[1,10,2]>profile[2,10,2] and max(profile[1,:,4])>1 and max(abs(profile[3:4,:,:]))<1e-9,
      "Only the wet pontoon throws a sheet, with a wider lip downwind");
    (sources,profile):=Entities.Hobie16.BowWave({3,0},strips,stations,widths,0);
    linear:=Rumoca.Marine.Environment.BowWavePatch.hullSources({3,0},strips,stations,widths,true);
    assert(max(abs(sources-linear))<1e-9,"Keep the unbroken low-speed potential");
    calm:=Rumoca.Marine.Environment.SpectralSea.shortWaves(0,0,10);
    wind:=Rumoca.Marine.Environment.SpectralSea.shortWaves(0,10,10);
    later:=Rumoca.Marine.Environment.SpectralSea.shortWaves(.1,10,10);
    assert(max(abs(calm[:,3]))<1e-9 and min(wind[:,3])>0 and min(wind[:,4]-later[:,4])>0,
      "Short waves respond to wind and advance on the model clock");
    passed:=true;
  end checkBowWaves;
  function checkPontoonMark "Both forward hulls meet the side of a floating mark"
    output Boolean passed;
  protected
    constant Real stations[7]={-2.52,-1.9,-.9,.15,1.12,1.95,2.52};
    constant Real widths[7]={.09,.156,.185,.184,.155,.093,.009};
    Real load[12],delta[3];
  algorithm
    for i in 1:2 loop
      delta:={-1.3*(3-2*i),1.80,0};
      load:=Rumoca.Marine.Sailing.MarkContact.markContact(delta,{1,(i-1)*Modelica.Constants.pi,0,0,0,0,-3,0,0,0,0},
        stations,widths,1.02,0,0,zeros(3),zeros(2),zeros(4,7),40000,1400);
      assert(load[2]>1000,"The bottom of the mark must not mask lateral contact with the hull");
      assert(max(abs(load[1:3]+load[7:9]))<1e-6 and
        max(abs(load[4:6]+load[10:12]+cross(delta,load[1:3])))<1e-6,
        "The reaction on the mark balances the force and moment on the boat");
    end for;
    load:=Rumoca.Marine.Sailing.MarkContact.markContact({-1.3,2.2,0},{1,0,0,0,0,0,-3,0,0,0,0},
      stations,widths,1.02,0,0,zeros(3),zeros(2),zeros(4,7),40000,1400);
    assert(max(abs(load))<1e-6,"A hull clear of the mark must feel no load");
    passed:=true;
  end checkPontoonMark;
  function checkMovingHoist "A magnet arriving over a moving receiver seats without a spurious closing speed"
    output Boolean passed;
  protected
    constant Real velocity[3]={15,0,0},dt=.02;
    constant Real receiver[3]={0,0,1},tip[3]={0,0,2};
    Real state[14],released[14];
  algorithm
    state:=Rumoca.Marine.Harbor.hoistCableStep(cat(1,receiver-dt*velocity,velocity,zeros(8)),
      dt,tip,velocity,1.04,0,receiver,velocity,identity(3),0,zeros(3),1,false,false);
    assert(state[14]>.5 and abs(state[13])<1e-9 and max(abs(state[1:3]-receiver))<1e-9,
      "Forward travel during the cable step must not move the magnet outside the keeper");
    released:=Rumoca.Marine.Harbor.hoistCableStep(state,dt,tip+dt*velocity,velocity,.99,-.1,
      receiver+dt*velocity,velocity,identity(3),0,zeros(3),.95,false,false);
    assert(released[14]<.5 and released[13]>0 and released[3]>receiver[3],
      "Taking up slack lifts the magnet clear of the moving receiver");
    passed:=true;
  end checkMovingHoist;
  function checkDvl
    output Boolean passed;
  protected
    constant Real phi=Modelica.Constants.pi/8;
    constant Real axes[4,3]=[sin(phi),0,-cos(phi);-sin(phi),0,-cos(phi);
      0,sin(phi),-cos(phi);0,-sin(phi),-cos(phi)];
    Real reference[4,3],observed[4,3],dz;
    Boolean valid;
  algorithm
    reference:=Rumoca.Marine.Sensors.dvlWorldPoints({2,3,-4},0,0,Modelica.Constants.pi/2,
      fill(2,4),axes);
    assert(abs(reference[1,2]-3-2*sin(phi))<1e-9 and
      abs(reference[1,3]+4+.15+2*cos(phi))<1e-9,
      "DVL beam uses the transducer offset, slant range and ENU attitude");
    observed:=reference;observed[:,3]:=observed[:,3]+fill(.10,4);
    (dz,valid):=Rumoca.Marine.Sensors.dvlHeightCorrection(observed,reference);
    assert(valid and abs(dz+.10)<1e-9,"Overlapping coplanar returns correct positive height bias downward");
    observed[1,3]:=observed[1,3]+.30;
    (dz,valid):=Rumoca.Marine.Sensors.dvlHeightCorrection(observed,reference);
    assert(not valid,"A discontinuous DVL footprint cannot constrain height");
    observed:=reference;observed[:,1]:=observed[:,1]+fill(5.,4);
    (dz,valid):=Rumoca.Marine.Sensors.dvlHeightCorrection(observed,reference);
    assert(not valid,"A spatially disjoint footprint cannot constrain height");
    passed:=true;
  end checkDvl;
  function checkStayPanelContact "Wire clearance, action/reaction and moment at an interior panel"
    output Boolean passed;
  protected
    constant Real cloth[8,3]=[0,0,0;1,0,0;2,0,0;3,0,0;0,0,1;1,0,1;2,0,1;3,0,1];
    constant Real folded[8,3]=[0,0,0;1,0,1;2,0,1;3,0,1;1,0,-1;0,1,0;2,1,0;3,1,0];
    Real wire[3,3],clothForce[8,3],wireForce[3,3],moment[3];
    Integer side;
  algorithm
    for trial in 1:2 loop
      side:=2*trial-3;
      wire:=[.5,side*.1,.24;.5,side*.002,.25;.5,side*.1,.26];
      (clothForce,wireForce):=Rumoca.Marine.Sailing.stayPanelContact(wire,cloth);
      assert(side*sum(wireForce[:,2])>1,"The interior of a panel repels the nearby wire on either tack");
      moment:=zeros(3);
      for i in 1:8 loop moment:=moment+cross(cloth[i,:],clothForce[i,:]); end for;
      for i in 1:3 loop moment:=moment+cross(wire[i,:],wireForce[i,:]); end for;
      for k in 1:3 loop
        assert(abs(sum(clothForce[:,k])+sum(wireForce[:,k]))<1e-9,"Contact preserves total force");
      end for;
      assert(max(abs(moment))<1e-9,"Contact preserves total moment");
    end for;
    wire[:,3]:=wire[:,3]+fill(2,3);
    (clothForce,wireForce):=Rumoca.Marine.Sailing.stayPanelContact(wire,cloth);
    assert(max(abs(clothForce))+max(abs(wireForce))<1e-10,"A finite stay beyond the sail has no contact");
    // The first half intersects both faces of a fold. Roundoff in the line-plane
    // coordinates must not send the reaction to the opposite side of the cable.
    for trial in 0:1 loop
      wire:=[.2,.2,-3.368;.2,.2,2.88+trial*1e-12;.2,.2,3.88+trial*1e-12];
      (clothForce,wireForce):=Rumoca.Marine.Sailing.stayPanelContact(wire,folded);
      assert(sum(wireForce[:,1])>2.8 and sum(wireForce[:,3])< -2.8,
        "Coincident face crossings keep the first face's normal");
    end for;
    passed:=true;
  end checkStayPanelContact;
  function checkEchoPacking "Verify independent bearing rows and near-to-far byte order"
    output Boolean passed;
  protected
    constant Real t=0.25;
    constant Integer hitCell=45;
    constant Real hitRange=(hitCell-0.5)*Rumoca.Marine.Sensors.ImagingSonar.rangeMax/Rumoca.Marine.Sensors.ImagingSonar.bins;
    Real ranges[Rumoca.Marine.Sensors.ImagingSonar.bearings,Rumoca.Marine.Sensors.ImagingSonar.verticalSamples], words[Rumoca.Marine.Sensors.ImagingSonar.bearings,32], profile[49];
    Real expected;
  algorithm
    ranges:=fill(Rumoca.Marine.Sensors.ImagingSonar.rangeMax,Rumoca.Marine.Sensors.ImagingSonar.bearings,Rumoca.Marine.Sensors.ImagingSonar.verticalSamples);
    ranges[1,:]:=fill(hitRange,Rumoca.Marine.Sensors.ImagingSonar.verticalSamples);
    (words,profile):=Rumoca.Marine.Sensors.ImagingSonar.formEcho(t,zeros(3),identity(3),ranges);
    assert(abs(profile[1]-hitRange)<1e-10 and max(abs(profile[2:49]))<1e-10,
      "Only the first bearing sees the reflector, at the center of its range cell");
    assert(mod(words[1,div(hitCell-1,4)+1],256)>100,
      "The near byte of the hit word contains the reflector");
    for bearing in 2:Rumoca.Marine.Sensors.ImagingSonar.bearings loop
      for w in 1:32 loop
        expected:=sum(256.0^(k-1)*floor(2*(1+Rumoca.Marine.Sensors.noise(t,4*(w-1)+k+3*bearing))) for k in 1:4);
        assert(abs(words[bearing,w]-expected)<0.5,"Each empty bearing retains its four noise bytes in range order");
      end for;
    end for;
    passed:=true;
  end checkEchoPacking;
  function checkCurrent "Current interpolation shares depth intervals between both components"
    import Rumoca.Marine.Environment.Current.residualAtDepth;
    output Boolean passed;
  protected
    constant Real profile[3,3]=[2,.8,-1;6,-.4,.6;14,.2,.2];
  algorithm
    assert(max(abs(residualAtDepth([5,.3,-.5],100)-{.3,-.5}))<1e-10,"One observation is uniform");
    assert(max(abs(residualAtDepth(profile,0)-{.8,-1}))<1e-10,"Clamp at the shallowest observation");
    assert(max(abs(residualAtDepth(profile,3)-{.5,-.6}))<1e-10,"Above the middle observation");
    assert(max(abs(residualAtDepth(profile,6)-{-.4,.6}))<1e-10,"Interpolate through the middle observation");
    assert(max(abs(residualAtDepth(profile,12)-{.05,.3}))<1e-10,"Respect different interval widths");
    assert(max(abs(residualAtDepth(profile,24)-{.2,.2}))<1e-10,"Clamp at the deepest observation");
    passed:=true;
  end checkCurrent;
  function check
    output Boolean passed;
  protected
    constant Real station[8,3]={{0.0,0.0,1.0*i} for i in 1:8};
    Real surface[32,32],probe[5],slope[2],eastPlus[5],eastMinus[5],dummy[32,32],ds[2];
    Real currentENU[3],plane[4],contact[7];
  algorithm
    (surface,probe,slope):=Rumoca.Marine.Environment.SpectralSea.field(8,11,.4,45000,13.7,0,{8,4,0},.45);
    assert(abs(surface[3,5]-probe[1])<1e-9,"FFT and probe must agree at a tile node");
    (dummy,eastPlus,ds):=Rumoca.Marine.Environment.SpectralSea.field(8,11,.4,45000,13.7,0,{8.001,4,0},.45);
    (dummy,eastMinus,ds):=Rumoca.Marine.Environment.SpectralSea.field(8,11,.4,45000,13.7,0,{7.999,4,0},.45);
    assert(abs((eastPlus[1]-eastMinus[1])/.002-slope[1])<1e-6,"East slope must differentiate the same wave field");
    currentENU:=Rumoca.Marine.Environment.Current.meanVelocity(0,0,10,0,.2,{.3,.1},.5);
    assert(max(abs(currentENU-{.32,.05,0}))<1e-10,"Current combines residual, tide, and wind in ENU");
    plane:=Rumoca.Marine.Sailing.jibMastPlane(station,identity(3),{2,0,0});
    assert(abs(plane[4]+2-.065)<1e-10 and abs(plane[1]-1)<1e-10,"At centreline the jib passes ahead of the spar");
    contact:=Rumoca.MultiBodyLie.Collision.boxBoxSupport({1.95,0,0},{1,1,1},identity(3),zeros(3),{1,1,1},identity(3));
    assert(abs(contact[1]+.05)<1e-10 and contact[2]>.999,"Overlapping boxes return signed depth and outward normal");
    passed:=true;
  end check;
  function checkStationLoads "Water velocity is sampled in world coordinates and loads act in body coordinates"
    output Boolean passed;
  protected
    constant Real arms[2,3]=[0,1,0;0,-1,0];
    constant Real worldToBody[3,3]=[0,1,0;-1,0,0;0,0,1];
    constant Real uniform[2,4]=[1,2,3,0;1,2,3,0];
    // Only the port-side patch has a valid sample. Its +2 world Y maps to +2 body X.
    constant Real gradient[2,4]=[1,2,5,0;0,10,10,10];
    Real wrench[6],moment[3];
  algorithm
    wrench:=Rumoca.Marine.Hydrodynamics.stationDrag(arms,uniform,uniform[1,:],worldToBody,
      {1,0,0},{0,0,1},1,{3,1,1},2);
    assert(max(abs(wrench))<1e-12,"Uniform flow is already included in the lumped drag");
    wrench:=Rumoca.Marine.Hydrodynamics.stationDrag(arms,gradient,uniform[1,:],worldToBody,
      zeros(3),zeros(3),.5,{3,1,1},2);
    assert(max(abs(wrench-{4,0,0,0,0,-4}))<1e-12,"Missing patches retain their area share");
    moment:=Rumoca.Marine.Hydrodynamics.ductRotationMoment(zeros(3),{0,0,1},arms,1000,.02);
    assert(max(abs(moment-{0,0,-20}))<1e-12,"Opposing ducts damp positive yaw");
    passed:=true;
  end checkStationLoads;
  function checkDockLoad "Rotated narrow dock pieces still act on the correct shell sites"
    import Rumoca.Collision.sampledLoad;
    output Boolean passed;
  protected
    constant Real sites[2,4]=[0,1,0,100;0,-1,0,100];
    constant Real boxes[2,7]=[0,0,3,1.2,.15,.2,Modelica.Constants.pi/2;0,-1,3,.15,.2,.2,0];
    Real load[6];
  algorithm
    load:=sampledLoad({0,0,3.19},identity(3),zeros(3),zeros(3),sites,boxes,1,zeros(2,3),fill({0,0,1,1},2));
    assert(max(abs(load-{0,0,56,0,0,0}))<1e-8,"Both contacts contribute once and their moments cancel");
    load:=sampledLoad({0,.3,3.19},identity(3),zeros(3),zeros(3),sites,boxes,1,zeros(2,3),fill({0,0,1,1},2));
    assert(max(abs(load-{0,0,28,-28,0,0}))<1e-8,"Only the aft site overlaps the rotated deck");
    load:=sampledLoad({.2,0,3.19},identity(3),zeros(3),zeros(3),sites,boxes,1,zeros(2,3),fill({0,0,1,1},2));
    assert(max(abs(load))<1e-8,"No force alongside the deck");
    load:=sampledLoad({0,0,3.19},identity(3),{0,0,1},zeros(3),sites,boxes,1,fill({0,0,1},2),fill({0,0,1,1},2));
    assert(max(abs(load-{0,0,56,0,0,0}))<1e-8,"No relative damping on a co-moving deck");
    passed:=true;
  end checkDockLoad;
  function checkHobieDockLoad "The two Hobie hulls hit the pontoon face and guide pile"
    import Rumoca.Marine.Sailing.Shore;
    import RumPakStd.Worlds.Ocean.Harbor;
    output Boolean passed;
  protected
    constant Real pontoon[96,3]=Shore.pontoonVertices();
    constant Integer triangles[188,3]=Shore.pontoonFaces();
    constant Real rotation[3,3]=[0,-1,0;1,0,0;0,0,1];
    Real hulls[2,96,3],boxes[18,7],load[6];
  algorithm
    boxes:=Harbor.jetty();
    for h in 1:2 loop
      for j in 1:96 loop
        hulls[h,j,:]:=pontoon[j,:]+{0,(3-2*h)*1.02,0};
      end for;
    end for;
    load:=Rumoca.Collision.meshObstacleLoad({40,15.19,.46},rotation,{0,3,0},zeros(3),hulls,triangles,boxes,zeros(18,3),2.85);
    assert(load[2]<-1000,"The seaward face stops an approaching Hobie");
    load:=Rumoca.Collision.meshObstacleLoad({35.81,15.34,.46},rotation,{0,3,0},zeros(3),hulls,triangles,
      boxes[5:5,:],zeros(1,3),2.85);
    assert(load[2]<-100,"A guide pile contacts the starboard hull");
    load:=Rumoca.Collision.meshObstacleLoad({33,15.19,.46},rotation,{0,3,0},zeros(3),hulls,triangles,boxes,zeros(18,3),2.85);
    assert(max(abs(load))==0,"The approach alongside the dock remains open");
    passed:=true;
  end checkHobieDockLoad;
  function checkJettySurface "Crests overtop both spans and pile runup reverses with the wind"
    import RumPakStd.Worlds.Ocean.Harbor.jettySurface;
    output Boolean passed;
  algorithm
    assert(jettySurface(40,18.5,3,0,0,0)>.84 and jettySurface(40,22,3,0,0,0)>.84,"Overtopping swell");
    assert(jettySurface(40,17.48,2.3,0,0,0)>.8,"Runup against the seaward edge");
    assert(abs(jettySurface(40,17.48,5,0,0,0)-1.6)<1e-8,"A submerged edge cannot trap a crest");
    assert(abs(jettySurface(40,18.5,-.2,0,0,0)+.064)<1e-8,"Sheltered trough under the pontoon");
    assert(jettySurface(36.68,17.75,.62,0,0,0)>jettySurface(36.68,17.75,.62,0,Modelica.Constants.pi,0)+.04,
      "Pile runup depends on approach");
    assert(abs(jettySurface(40,-5,1,0,0,0)-1)<1e-8,"Offshore crest height");
    assert(abs(RumPakStd.Worlds.Ocean.Harbor.gangwayReach(2)^2+(2-.84)^2-6.45^2)<1e-8,"Hinged span");
    passed:=true;
  end checkJettySurface;
initial algorithm
    assert(checkSurvey(),"Survey triangle interpolation");
    assert(checkJettySurface(),"Jetty surface response");
    assert(checkDockLoad(),"Harbor shell and jetty contacts");
    assert(checkHobieDockLoad(),"Hobie dock obstacle collision");
    assert(checkBowWaves(),"Hobie bow and wind waves");
    assert(checkPontoonMark(),"Pontoon contact with race marks");
    assert(checkMovingHoist(),"Moving davit capture and release");
    assert(checkStationLoads(),"Hull station and duct load conventions");
    assert(checkCurrent(),"Depth dependent current");
    assert(check(),"Marine physics invariants");
    assert(checkDvl(),"DVL keyframe geometry and correspondence gates");
    assert(checkStayPanelContact(),"Finite forestay contact and balanced reaction");
    assert(checkEchoPacking(),"Imaging sonar packing and bearing isolation");
end MarinePhysicsTests;
