within Rumoca.Rendering;
model ViewMarker "Project an ENU position for a screen label or a clipped visor symbol"
  input Real viewProjection[16] "Column-major, scene coordinates right, up, back";
  input Real east, north, altitude;
  input Real width, height, lift;
  output Real clipX, clipY, clipW "Keep homogeneous coordinates for off-screen arrows";
  output Real pixelX, pixelY, visible;
protected
  Real clipZ, w;
equation
  clipX = viewProjection[1]*east + viewProjection[5]*altitude - viewProjection[9]*north + viewProjection[13];
  clipY = viewProjection[2]*east + viewProjection[6]*altitude - viewProjection[10]*north + viewProjection[14];
  clipZ = viewProjection[3]*east + viewProjection[7]*altitude - viewProjection[11]*north + viewProjection[15];
  clipW = viewProjection[4]*east + viewProjection[8]*altitude - viewProjection[12]*north + viewProjection[16];
  w = max(1e-12, clipW);
  visible = noEvent(if clipW > 1e-12 and abs(clipZ) <= w and max(abs(clipX),abs(clipY)) <= 1.05*w then 1 else 0);
  pixelX = noEvent(floor((1 + clipX/w)*width*0.5 + 0.5));
  pixelY = noEvent(floor((1 - clipY/w)*height*0.5 - lift + 0.5));
end ViewMarker;
