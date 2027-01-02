// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package GroundView "Flat ENU reference surface and survey grid"
  model Layout "The interactive grid ends on a whole division. Pack grids supply their own span."
    input Real custom, sizeMetres, gridMetres, spacing;
    output Real floorRadius, gridRadius, divisions, pitch, floorZ, lineZ;
  equation
    pitch=noEvent(if spacing>0 then spacing else 1);
    floorRadius=noEvent(if custom>0 then sizeMetres/2 else 512);
    gridRadius=noEvent(if custom>0 then gridMetres/2 else pitch*floor(256/pitch));
    divisions=noEvent(if gridRadius>0 and (custom<=0 or spacing>0) then min(500,floor(gridRadius/pitch)) else -1);
    floorZ=-.012;
    lineZ=floorZ+.01;
  end Layout;

  model Stripe "Transverse bounds of each pair of perpendicular lines, including the two origin axes"
    input Real division,pitch;
    output Real low,high;
  protected
    Real halfWidth;
  equation
    halfWidth=noEvent(if abs(division)<.5 then .025 else .012);
    low=division*pitch-halfWidth;
    high=division*pitch+halfWidth;
  end Stripe;

  model Paint "Linear RGB for the floor, principal axes and ordinary lines"
    input Real layer,custom,r,g,b;
    output Real red,green,blue;
  equation
    red=(noEvent(if custom>0 then r elseif layer<.5 then 45 elseif layer<1.5 then 139 else 68)/255)^2.2;
    green=(noEvent(if custom>0 then g elseif layer<.5 then 67 elseif layer<1.5 then 185 else 93)/255)^2.2;
    blue=(noEvent(if custom>0 then b elseif layer<.5 then 71 elseif layer<1.5 then 181 else 96)/255)^2.2;
  end Paint;
  annotation(Documentation(info="<html>
<p><code>Layout</code> rounds the interactive grid radius down to a whole pitch. With a 10 m
pitch the default grid reaches 250 m on each side. A custom grid with nonpositive spacing
disables divisions.</p>
</html>"));
end GroundView;
