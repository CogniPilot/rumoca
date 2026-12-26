within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

record ManualSettings "Pilot stick shaping and motion limits for the RDD2"
  extends Rumoca.Control.Multirotor.Manual.Settings(
    samplePeriod=0.01,
    stickDeadband=0.1,
    stickExpo=0.6,
    horizontalSpeed_m_s=5.0,
    climbSpeed_m_s=2.0,
    descentSpeed_m_s=1.0,
    horizontalAcceleration_m_s2=3.0,
    verticalAcceleration_m_s2=3.0,
    jerk_m_s3=8.0,
    headingRate_rad_s=1.5,
    headingRateTimeConstant_s=0.08,
    horizontalLeash_m=2.0,
    verticalLeash_m=1.0,
    horizontalSpeedLeash_m_s=2.0,
    verticalSpeedLeash_m_s=1.0,
    headingLeash_rad=0.5235987755982988);
end ManualSettings;
