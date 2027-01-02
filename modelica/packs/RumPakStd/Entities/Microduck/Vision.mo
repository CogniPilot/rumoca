within RumPakStd.Entities.Microduck;
package Vision "Image processing of Three.js sensor pixels"
  function redCentroid "Centroid of the red-dominant pixels in normalised image coordinates, and whether any is visible"
    input Real rgb[:,:,3];
    output Real centroid[2];
    output Boolean visible;
  protected
    Real weight;
    Real total;
    Real horizontal;
    Real vertical;
  algorithm
    total:=0;
    horizontal:=0;
    vertical:=0;
    centroid:={0,0};
    visible:=false;
    for row in 1:size(rgb,1) loop
      for column in 1:size(rgb,2) loop
        weight:=max(0,rgb[row,column,1]-max(rgb[row,column,2],rgb[row,column,3]));
        total:=total+weight;
        horizontal:=horizontal+weight*(column-0.5)/size(rgb,2);
        vertical:=vertical+weight*(row-0.5)/size(rgb,1);
      end for;
    end for;
    if total>1e-6 then
      centroid:={2*horizontal/total-1,1-2*vertical/total};
      visible:=true;
    end if;
    annotation(Documentation(info="<html>
<p>The weight of each pixel is the positive excess of red over the larger of green and blue. A
single red pixel at the upper left of a 2 by 2 black image gives <code>{-0.5,0.5}</code>.
Visibility requires a total weight above 1e-6.</p>
</html>"));
  end redCentroid;
  annotation(Documentation(info="<html>
<p>Supply an RGB image indexed by row, column and channel to
<a href=\"modelica://RumPakStd.Entities.Microduck.Vision.redCentroid\">redCentroid</a>.
Inspect the visibility flag before interpreting a zero centroid, which can also mean that a
red patch is centred.</p>
</html>"));
end Vision;
