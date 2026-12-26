within RumPakStd.Entities.F16;
model PitchRateTrim "Instantaneous horizontal-flight trim at a 0.1 rad/s pitch rate"
  extends Trim(airframe(centreOfGravity=0.30),eulerRate={0,0.1,0});
end PitchRateTrim;
