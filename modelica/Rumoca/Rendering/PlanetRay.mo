// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model PlanetRay "View-ray intervals at the ground, atmosphere, and cloud layer"
  input Real raySquared "Squared direction length after scaling the ellipsoid to a sphere";
  input Real eyeDotRay "Dot product in the scaled frame";
  input Real impactSquared "Squared distance of the view line from the center in the scaled frame";
  input Real eyeSquaredOffset "Scaled squared eye radius minus one, computed in double precision";
  input Real atmosphereOffset, cloudBaseOffset, cloudTopOffset "Squared shell radii minus one";
  output Real groundDistance "First ground hit, or -1";
  output Real atmosphereStart, atmosphereEnd "Visible atmospheric interval, empty when end <= start";
  output Real cloudStart, cloudEnd "Visible front cloud interval, empty when end <= start";
protected
  Real groundDiscriminant, atmosphereRoot, cloudBaseRoot, cloudTopRoot;
  Real visibleEnd, cloudOuterStart, cloudInnerStart, cloudInnerEnd;
  Real cloudTopDiscriminant, cloudBaseDiscriminant;
equation
  groundDiscriminant = raySquared*(1-impactSquared);
  groundDistance = noEvent(if groundDiscriminant >= 0 and eyeDotRay < 0 then 1 else 0)
    *(1+eyeSquaredOffset/max(1e-10,-eyeDotRay+sqrt(max(0,groundDiscriminant))))-1;
  visibleEnd = noEvent(if groundDistance >= 0 then groundDistance else 100);
  atmosphereRoot = sqrt(max(0,raySquared*(1+atmosphereOffset-impactSquared)));
  atmosphereStart = max(0,(-eyeDotRay-atmosphereRoot)/raySquared);
  atmosphereEnd = min(visibleEnd,(-eyeDotRay+atmosphereRoot)/raySquared);
  cloudTopDiscriminant = raySquared*(1+cloudTopOffset-impactSquared);
  cloudBaseDiscriminant = raySquared*(1+cloudBaseOffset-impactSquared);
  cloudTopRoot = sqrt(max(0,cloudTopDiscriminant));
  cloudBaseRoot = sqrt(max(0,cloudBaseDiscriminant));
  cloudOuterStart = max(0,(-eyeDotRay-cloudTopRoot)/raySquared);
  cloudInnerStart = (-eyeDotRay-cloudBaseRoot)/raySquared;
  cloudInnerEnd = (-eyeDotRay+cloudBaseRoot)/raySquared;
  cloudStart = noEvent(if cloudBaseDiscriminant > 0 and cloudInnerStart <= cloudOuterStart
    then max(cloudOuterStart,cloudInnerEnd) else cloudOuterStart);
  cloudEnd = min(visibleEnd,noEvent(if cloudBaseDiscriminant > 0 and cloudInnerStart > cloudOuterStart
    then cloudInnerStart else (-eyeDotRay+cloudTopRoot)/raySquared));
end PlanetRay;
