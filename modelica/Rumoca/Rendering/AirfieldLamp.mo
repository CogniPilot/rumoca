// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package AirfieldLamp "Point lights for an airfield survey"
  model Lens "Range, viewing direction and response of one surveyed lamp"
    input Real rangeX(unit="m"), rangeY(unit="m"), rangeZ(unit="m") "Separation in a single orthonormal frame";
    input Real dx(unit="m"), dz(unit="m") "Horizontal vector from lamp to observer in the survey frame";
    input Real axisX, axisZ "Horizontal unit emission axis or zero for an omnidirectional light";
    input Real power, circuit, seconds(unit="s"), sunHeight, visibility(unit="m");
    output Real distance(unit="m"), diameter, radiance;
  protected
    Real side;
    LampProfile profile(seconds=seconds, sunHeight=sunHeight, visibility=visibility,
      distance=distance, side=side, power=power, circuit=circuit);
  equation
    distance = max(0.01, sqrt(rangeX*rangeX + rangeY*rangeY + rangeZ*rangeZ));
    side = noEvent(if axisX*axisX + axisZ*axisZ < 0.5 then 1 else (dx*axisX + dz*axisZ)/distance);
    diameter = profile.diameter;
    radiance = profile.radiance;
  end Lens;

  model AirfieldVertex "Directional lamp response and depth bias at the lens centre"
    input Real eyeX(unit="m"), eyeY(unit="m"), eyeZ(unit="m") "Lamp in camera coordinates";
    input Real cameraX(unit="m"), cameraZ(unit="m"), x(unit="m"), z(unit="m") "Camera and lamp on the survey plane";
    input Real axisX, axisZ "Horizontal emission axis, zero for an omnidirectional lamp";
    input Real power, circuit, seconds(unit="s"), sunHeight, visibility(unit="m");
    input Real pixels "Display pixels per nominal pixel";
    input Real clipZ, clipW "Homogeneous depth and scale";
    output Real depth, diameter, radiance;
  protected
    Lens lamp(rangeX=eyeX, rangeY=eyeY, rangeZ=eyeZ, dx=cameraX-x, dz=cameraZ-z,
      axisX=axisX, axisZ=axisZ, power=power, circuit=circuit, seconds=seconds,
      sunHeight=sunHeight, visibility=visibility);
  equation
    depth = clipZ - clipW*1.8e-7;
    diameter = pixels*lamp.diameter;
    radiance = lamp.radiance;
  end AirfieldVertex;

  model AirfieldFragment "Circular lens coverage and colour over the point footprint"
    input Real u, v "Coordinates across the unit square";
    input Real tintR, tintG, tintB, radiance;
    output Real red, green, blue, coverage;
  protected
    Real x, y, radiusSquared;
    LampPixel pixel(r2=radiusSquared, radiance=1);
  equation
    x = 2*u - 1;
    y = 2*v - 1;
    radiusSquared = x*x + y*y;
    coverage = noEvent(if radiusSquared > 1 then 0 else 1);
    red = tintR*radiance*pixel.glow;
    green = tintG*radiance*pixel.glow;
    blue = tintB*radiance*pixel.glow;
  end AirfieldFragment;

  annotation(Documentation(info="<html>
<p>Use <code>AirfieldVertex</code> and <code>AirfieldFragment</code> to draw a
survey lamp as a circular point. The tiled survey in
<a href=\"modelica://Rumoca.Rendering.SurveyProjection.SurveyLight\">SurveyLight</a>
uses the same <code>Lens</code> component.</p>
<p>Supply the lamp centre in camera coordinates in metres for range. For
direction, give the camera and lamp positions and emission axis in the
horizontal survey plane (X east, Z south). A zero axis emits in every
direction. A unit axis may be rounded when packed into the survey.
Use decoded power, the circuit identifier, elapsed seconds, the sine of
the solar elevation and visibility in metres as in
<a href=\"modelica://Rumoca.Rendering.LampProfile\">LampProfile</a>.</p>
<p>The vertex returns biased clip-space depth, diameter in display pixels
and radiance. Pass that radiance and the lamp's linear RGB tint to the
fragment with both coordinates ranging from zero to one. Keep samples
with unit coverage, including the rim, and add their RGB values to the scene.</p>
</html>"));
end AirfieldLamp;
