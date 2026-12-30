// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model TerrainRefinement "Screen coverage of a streaming terrain quadtree split"
  input Real width(unit="m") "Width of the parent tile";
  input Real rangeToFocus(unit="m") "Camera distance to the orbit target";
  input Real offset(unit="m") "Horizontal distance from target to nearest point of parent tile";
  input Real focalPixels "Focal length of the view in logical pixels";
  input Real level "Parent level, starting at zero";
  input Real selected "Negative for automatic, otherwise the requested level";
  input Real ready "One once all four children are resident";
  input Real previous "Progress of the previous fade";
  input Real previousTarget "Last requested endpoint for hysteresis";
  input Real seconds(unit="s") "Time since the previous frame";
  output Real progress "Linear time along a reversible fade";
  output Real fraction "Fraction to give the children this frame";
  output Real request "One when child tiles should be prefetched or retained";
  output Real target "Desired fraction before accounting for download time";
protected
  Real diameter, stepSize;
  LevelOfDetail coverage(pixels=progress,center=0.5,band=1,pixelX=0,pixelY=0);
equation
  diameter=min(1200,max(1,focalPixels))*width /
    max(1,sqrt(rangeToFocus^2 + (1.6*offset)^2));
  target=noEvent(if selected>=0 then (if level<selected then 1 else 0)
    else if diameter>=1080 then 1 else if diameter<=920 then 0 else previousTarget);
  stepSize=min(0.25,max(0,seconds)/0.22);
  progress=noEvent(if ready<0.5 then 0 else
    min(previous+stepSize,max(previous-stepSize,target)));
  fraction=coverage.nearWeight;
  request=noEvent(if previous>0 or target>0 or (selected<0 and diameter>810)
    then 1 else 0);
  annotation(Documentation(info="<html>
<p>Evaluate once per parent and view. Projected width selects an endpoint
with hysteresis. Elapsed time drives <code>LevelOfDetail</code>, so a stationary
view always settles on one level. Start fetching a
little before the transition. Keep the parent until all four child tiles
are ready. A bounded change per frame prevents a late download or a long
frame from causing an instantaneous switch.</p>
<p>For a parent interval [a, b), split at a + (b - a) times the fraction.
Each child inherits the lower interval and the parent retains the upper
one. Test both against the same screen-space threshold in the fragment
shader. Siblings cover different ground. Only the presentation changes,
so collisions and recorded positions stay independent of the camera.</p>
</html>"));
end TerrainRefinement;
