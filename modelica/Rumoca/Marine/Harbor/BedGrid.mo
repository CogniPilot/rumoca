within Rumoca.Marine.Harbor;
package BedGrid "Harbor grid in local ENU coordinates with millimetre-rounded soundings"
  constant Real datum=-13.7,low=-72,high=12,spacing=2;
  constant Integer cells=42;
  constant Real abyssEast=-30,abyssNorth=-30,abyssEastRadius=15,abyssNorthRadius=12;

  function smoothRamp
    input Real x;
    output Real y;
  protected
    Real t;
  algorithm
    t:=min(1,max(0,x));
    y:=t*t*(3-2*t);
  end smoothRamp;

  function sounding "Depth below sea level in millimetres at a zero-based node"
    input Integer i,j;
    output Integer depth;
  protected
    Real east,north,rim,bench,u,abyss,furrows;
  algorithm
    east:=low+i*spacing;
    north:=low+j*spacing;
    rim:=smoothRamp(min({east-low,high-east,north-low,high-north})/8);
    bench:=smoothRamp((sqrt((east-10)^2+north^2)-30)/14);
    u:=((east-abyssEast)/abyssEastRadius)^2+((north-abyssNorth)/abyssNorthRadius)^2;
    abyss:=34*max(0,1-u)^2;
    furrows:=bench*rim*(.34*(1-cos(.44*north+.065*east+.65*sin(.085*east)))+
      .15*(1-cos(.26*east-.21*north)));
    depth:=-integer(floor((datum-abyss-furrows)*1000+.5));
  end sounding;

  function survey
    output Integer depths[(cells+1)^2];
  algorithm
    for i in 0:cells loop
      for j in 0:cells loop
        depths[i*(cells+1)+j+1]:=sounding(i,j);
      end for;
    end for;
  end survey;
  // Resolve the survey once during translation. Both the FMU and the chart
  // sample the same soundings without evaluating the seabed profile per step.
  constant Integer grid[(cells+1)^2]=survey();

  model Sample "Chart projection at a single surveyed node"
    input Real eastIndex=0,northIndex=0;
    output Real elevation=-sounding(integer(eastIndex),integer(northIndex))/1000;
    output Real minimum=low,maximum=high,stepSize=spacing,base=datum;
    output Integer cellCount=cells;
    output Real eastCenter=abyssEast,northCenter=abyssNorth;
    output Real eastRadius=abyssEastRadius,northRadius=abyssNorthRadius;
  end Sample;

  function facet "Plane through three survey samples. The harbor and beach use opposite diagonals."
    input Real a,b,c,d "SW, SE, NW, NE elevations";
    input Real u,v "East and north fractions within the cell";
    input Real dx,dy "Survey spacing";
    input Real rising "1 for SW to NE and 0 for SE to NW";
    output Real height,eastSlope,northSlope;
  algorithm
    eastSlope:=(if (if rising>0 then u>=v else u+v<=1) then b-a else d-c)/dx;
    northSlope:=(if (if rising>0 then u<v else u+v<=1) then c-a else d-b)/dy;
    height:=if rising>0 then
        (if u>=v then (1-u)*a+(u-v)*b+v*d else (1-v)*a+(v-u)*c+u*d)
      else (if u+v<=1 then (1-u-v)*a+u*b+v*c else (u+v-1)*d+(1-v)*b+(1-u)*c);
    annotation(Inline=true,
    Documentation(info="<html>
<p>Supply southwest, southeast, northwest and northeast elevations in that order. The
fractional coordinates run east and north from the southwest corner. Use positive
spacings in the same units as elevation for dimensionless slopes.</p>
<p>For corner heights 0, 2, 4 and 8 m, the centre lies at 4 m along the
southwest–northeast diagonal (<code>rising=1</code>) and 3 m along the other diagonal
(<code>rising=0</code>). The two triangulations can give different results within a
cell.</p>
</html>"));
  end facet;

  function adjacent
    input Integer i,j "Zero-based indices of the southwest grid node";
    output Real south,north;
  protected
    constant Integer depthMm[(cells+1)^2]=grid;
    Integer k;
  algorithm
    // Clamp the east index as in the original row selector. Index zero signals
    // a missing north neighbor through the ordinary Modelica array bounds check.
    k:=if j>=0 and j<cells then (cells+1)*min(cells,max(0,i))+j+1 else 0;
    south:=.001*(0-depthMm[k]);north:=.001*(0-depthMm[k+1]);
    annotation(Inline=false);
  end adjacent;
  annotation(Documentation(info="<html>
<p>The survey has 43 nodes per axis, from −72 m to 12 m in 2 m steps. East and north
indices start at zero. North varies fastest in the flattened <code>grid</code>. Each
stored depth is in millimetres. Multiply by −0.001 for elevation in metres, as in
<a href=\"modelica://Rumoca.Marine.Harbor.BedGrid.Sample\">Sample</a>.</p>
<p>Between nodes use <a href=\"modelica://Rumoca.Marine.Harbor.BedGrid.facet\">facet</a>
with the diagonal of the relevant survey.</p>
</html>"));
end BedGrid;
