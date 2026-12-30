within RumPakStd.Entities.BoschMicFusion9000;
model Mounted "PTZ housing on a parent entity"
  extends Rumoca.Simulation.Robotics.MountedEntity;
  Rumoca.Simulation.Core.CommandedSlot command(final n=3)
    "Pan and tilt rates in rad/s, visible zoom from 1 to 30";
  output CameraExposure.Frame visible=plant.visible.frame;
  output CameraExposure.Frame thermal=plant.thermal.frame;
protected
  Plant plant(position=rendered.pose.r,
    mountToWorld=Rumoca.LieGroups.SO3.Quat.to_DCM(rendered.pose.q),
    requestedPanRate=command.u[1],requestedTiltRate=command.u[2],opticalZoom=command.u[3]);
equation
  rendered.nLinks=0;
end Mounted;
