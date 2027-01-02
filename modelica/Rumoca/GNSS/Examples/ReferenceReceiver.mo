within Rumoca.GNSS.Examples;
block ReferenceReceiver "GPS receiver for the archived broadcast constellation"
  extends UrbanGpsReceiver(week=ReferenceNavigation.week,startTow=ReferenceNavigation.startTow);
  output Real navigation[ReferenceNavigation.nSatellites,5];
  GpsL1Satellite gps01(
    nav=ReferenceNavigation.nav[1],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps02(
    nav=ReferenceNavigation.nav[2],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps03(
    nav=ReferenceNavigation.nav[3],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps04(
    nav=ReferenceNavigation.nav[4],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps05(
    nav=ReferenceNavigation.nav[5],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps06(
    nav=ReferenceNavigation.nav[6],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps07(
    nav=ReferenceNavigation.nav[7],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps08(
    nav=ReferenceNavigation.nav[8],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps09(
    nav=ReferenceNavigation.nav[9],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps10(
    nav=ReferenceNavigation.nav[10],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps11(
    nav=ReferenceNavigation.nav[11],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps12(
    nav=ReferenceNavigation.nav[12],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps13(
    nav=ReferenceNavigation.nav[13],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps14(
    nav=ReferenceNavigation.nav[14],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps15(
    nav=ReferenceNavigation.nav[15],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps16(
    nav=ReferenceNavigation.nav[16],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps17(
    nav=ReferenceNavigation.nav[17],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps18(
    nav=ReferenceNavigation.nav[18],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps19(
    nav=ReferenceNavigation.nav[19],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps20(
    nav=ReferenceNavigation.nav[20],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps21(
    nav=ReferenceNavigation.nav[21],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps22(
    nav=ReferenceNavigation.nav[22],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps23(
    nav=ReferenceNavigation.nav[23],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps24(
    nav=ReferenceNavigation.nav[24],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps25(
    nav=ReferenceNavigation.nav[25],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps26(
    nav=ReferenceNavigation.nav[26],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps27(
    nav=ReferenceNavigation.nav[27],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps28(
    nav=ReferenceNavigation.nav[28],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps29(
    nav=ReferenceNavigation.nav[29],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps30(
    nav=ReferenceNavigation.nav[30],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps31(
    nav=ReferenceNavigation.nav[31],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
  GpsL1Satellite gps32(
    nav=ReferenceNavigation.nav[32],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);
equation
  navigation[1,:] = gps01.navigation;
  navigation[2,:] = gps02.navigation;
  navigation[3,:] = gps03.navigation;
  navigation[4,:] = gps04.navigation;
  navigation[5,:] = gps05.navigation;
  navigation[6,:] = gps06.navigation;
  navigation[7,:] = gps07.navigation;
  navigation[8,:] = gps08.navigation;
  navigation[9,:] = gps09.navigation;
  navigation[10,:] = gps10.navigation;
  navigation[11,:] = gps11.navigation;
  navigation[12,:] = gps12.navigation;
  navigation[13,:] = gps13.navigation;
  navigation[14,:] = gps14.navigation;
  navigation[15,:] = gps15.navigation;
  navigation[16,:] = gps16.navigation;
  navigation[17,:] = gps17.navigation;
  navigation[18,:] = gps18.navigation;
  navigation[19,:] = gps19.navigation;
  navigation[20,:] = gps20.navigation;
  navigation[21,:] = gps21.navigation;
  navigation[22,:] = gps22.navigation;
  navigation[23,:] = gps23.navigation;
  navigation[24,:] = gps24.navigation;
  navigation[25,:] = gps25.navigation;
  navigation[26,:] = gps26.navigation;
  navigation[27,:] = gps27.navigation;
  navigation[28,:] = gps28.navigation;
  navigation[29,:] = gps29.navigation;
  navigation[30,:] = gps30.navigation;
  navigation[31,:] = gps31.navigation;
  navigation[32,:] = gps32.navigation;
  annotation(Documentation(info="<html>
<p>The receiver uses a common epoch and sampling period for all archived channels.
<code>navigation</code> has one row per satellite in the reference data and five columns. See
<a href=\"modelica://Rumoca.GNSS.Examples.OpenSky\">OpenSky</a> for the enclosing
experiment.</p>
</html>"));
end ReferenceReceiver;
