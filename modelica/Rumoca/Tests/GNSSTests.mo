within Rumoca.Tests;
model GNSSTests "GPS orbit, open sky, image geometry and receiver tracking controls"
  function run
    output Boolean passed;
  protected
    constant Real pi = Modelica.Constants.pi;
    constant GNSS.GpsEphemeris ephemeris = GNSS.Examples.ReferenceNavigation.nav[2];
    constant Geodesy.GeodeticOrigin equator = Geodesy.GeodeticOrigin();
    // IGS0OPSFIN_20250010000_01D_15M_ORB.SP3, G02 at noon GPS time.
    Real orbit[3],rollover[3];
    Real clockBias,clockAtRollover;
    Real antenna[3] = {10,0,1};
    Real lineOfSight[3] = {990,0,99};
    Real directRange = sqrt(lineOfSight*lineOfSight);
    Real expectedEcho = sqrt(1010^2+99^2)-directRange;
    GNSS.GpsSky sky = GNSS.GpsSky(2,true,true,pi/2,Modelica.Math.atan2(99,990),
      lineOfSight/directRange,directRange,0);
    GNSS.GpsSky expired;
    GNSS.GpsSky referenceLook;
    GNSS.ReflectingSurface wall = GNSS.ReflectingSurface(corner={0,-20,0},edgeU={0,40,0},edgeV={0,0,30});
    GNSS.ReflectingSurface screen = GNSS.ReflectingSurface(corner={20,-5,0},edgeU={0,10,0},edgeV={0,0,2.5},amplitude=0);
    GNSS.L1Observation observation;
    Real paths[3,6];
    Integer casts;
    Real truth[3] = {18,-6,2};
    Real satellites[5,3] = {{2e7,0,1e7},{-2e7,0,1e7},{0,2e7,1e7},{0,-2e7,1e7},{0,0,2e7}};
    Real measurements[5,5],separation[3];
    GNSS.GpsFix fix;
  algorithm
    (orbit,clockBias) := GNSS.propagateGps(ephemeris,2347,302400);
    assert(Tests.Assertions.maxAbsVector(orbit-{-17312041.042,-3826598.069,20359737.880}) < 4,
      "GPS LNAV position did not match the IGS reference");
    (rollover,clockAtRollover) := GNSS.propagateGps(ephemeris,2348,-302400);
    assert(Tests.Assertions.maxAbsVector(orbit-rollover) < 1e-5 and abs(clockBias-clockAtRollover) < 1e-12,
      "Equivalent GPS week coordinates changed the orbit or clock");
    expired := GNSS.gpsLook(ephemeris,2347,350000,{6378137,0,0},
      Geodesy.ecefToEnuRotation(Geodesy.GeodeticOrigin()));
    assert(not expired.inFitInterval,"A stale GPS broadcast record remained in its curve-fit interval");

    // IGS final SP3, G23 at noon GPS time on 2025-01-01. Interpolate at
    // transmission and rotate the equatorial receiver into that ECEF frame.
    // Allow broadcast orbit error. Reversing Earth rotation moves the range by 63 m.
    referenceLook := GNSS.gpsLook(GNSS.Examples.ReferenceNavigation.nav[23],
      2347,302400,Geodesy.wgs84Ecef(equator),Geodesy.ecefToEnuRotation(equator));
    assert(referenceLook.healthy and referenceLook.inFitInterval and
      abs(referenceLook.range-22906690.85938467) < 6,
      "GPS geometric range did not match the IGS reference with Earth rotation");
    assert(abs(referenceLook.azimuth-4.671953549501361) < 5e-7 and
      abs(referenceLook.elevation-0.47340793330342457) < 5e-7,
      "GPS azimuth or elevation did not match the IGS reference");

    (observation,casts) := GNSS.receiveL1(sky,antenna,zeros(0,15));
    assert(observation.available and observation.directVisible and observation.reflections == 0 and
      abs(observation.codeBias) < 1e-6 and abs(observation.relativePowerDb) < 1e-6 and casts == 0,
      "Open sky should track a direct, unbiased signal without geometry queries");

    (paths,casts) := GNSS.traceL1Paths(sky,antenna,{GNSS.packSurface(wall),GNSS.packSurface(screen)});
    assert(paths[1,2] == 0 and paths[2,2] > 0 and paths[3,2] == 0,
      "The screen should block the direct ray and leave the finite-wall reflection");
    assert(abs(paths[2,4]) < 1e-8 and abs(paths[2,1]-expectedEcho) < 1e-8,
      "Image geometry did not give the analytic reflection delay");
    (observation,casts) := GNSS.receiveL1(sky,antenna,{GNSS.packSurface(wall),GNSS.packSurface(screen)});
    assert(observation.available and not observation.directVisible and observation.reflections == 1 and
      abs(observation.codeBias-expectedEcho) < 1e-6 and observation.relativePowerDb < -8,
      "A reachable echo should give an NLOS-only biased, weaker observation");

    (observation,casts) := GNSS.receiveL1(sky,antenna,{GNSS.packSurface(screen)});
    assert(not observation.available and not observation.directVisible and observation.reflections == 0,
      "An absorbing obstruction with no reflected path should yield no measurement");
    (observation,casts) := GNSS.receiveL1(sky,antenna,{GNSS.packSurface(wall)},elevationMask=pi/4);
    assert(not observation.available and casts == 0,"The horizon mask must reject low satellites before tracing");

    for i in 1:5 loop
      separation := satellites[i,:]-truth;
      measurements[i,:] := cat(1,satellites[i,:],{sqrt(separation*separation)+120,1});
    end for;
    fix := GNSS.solvePosition(measurements,zeros(3));
    assert(fix.valid and fix.satellites == 5 and Tests.Assertions.maxAbsVector(fix.antennaEnu-truth) < 1e-3 and
      abs(fix.clockBias*GNSS.lightSpeed-120) < 1e-3 and fix.residualRms < 1e-3,
      "Weighted pseudoranges did not recover the known ENU position and clock bias");
    fix := GNSS.solvePosition(measurements[1:3,:],zeros(3));
    assert(not fix.valid and fix.satellites == 3,"Fewer than four satellites cannot resolve position and clock");
    fix := GNSS.solvePosition(cat(1,measurements[1:3,:],measurements[1:1,:]),zeros(3));
    assert(not fix.valid,"Repeated satellites cannot make an underdetermined geometry valid");

    passed := true;
  end run;

  parameter Boolean passed = run();
equation
  assert(passed,"GNSS assertions did not complete");
  annotation(experiment(StopTime=1));
end GNSSTests;
