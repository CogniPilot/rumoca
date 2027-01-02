within Rumoca.Vision.Features;
// FAST-9 samples a radius-three circle, not every cell of a square patch.
package FastCircleStencil "Clockwise radius-three pixel offsets for FAST-9"
  constant Integer radius = 3;
  constant Integer sampleCount = 16;
  // Row/column offsets, clockwise from the top of the radius-three circle.
  constant Integer offsets[sampleCount,2] = [
    -3,0; -3,1; -2,2; -1,3; 0,3; 1,3; 2,2; 3,1;
    3,0; 3,-1; 2,-2; 1,-3; 0,-3; -1,-3; -2,-2; -3,-1];
  annotation(Documentation(info="<html>
<p>The 16 rows are row and column offsets on a circle of radius three pixels. Start three rows
above the centre and proceed clockwise. Keep this order when testing contiguous arcs that
cross the end of the array.</p>
</html>"));
end FastCircleStencil;
