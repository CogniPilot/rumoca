within Rumoca.GNSS.Examples;
block ReferenceReceiver "GPS receiver for the archived broadcast constellation"
  extends UrbanGpsReceiver(week=ReferenceNavigation.week,startTow=ReferenceNavigation.startTow);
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
end ReferenceReceiver;
