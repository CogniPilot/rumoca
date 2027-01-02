within RumPakStd.Worlds.MovingCompany;
package Layout "Local east, north and up in metres, with the first riser at east zero"
  constant Real landing[1,7]={{4.30,0,0.75,1.10,1.20,0.75,0}};
  constant Real approach[2]={-1.35,0} "Foot-centre reference facing east";
  constant Real pickup[2]={4.55,0} "Box centre on the landing";
  constant Real destination[2]={-2.05,-0.86} "Set-down centre on the floor";
  constant Real cartonSize[3]={0.40,0.48,0.36} "Outer dimensions along east, north and up";
  constant Real cartonMass(unit="kg")=10 "Simulated payload";
  constant Real handhold[4]={0.122,0.042,0.105,0.005}
    "Slot width, slot height, centre below lid and wall thickness in metres";
  constant Real cartonSizes[6,3]={{0.40,0.48,0.36},{0.28,0.36,0.35},{0.321,0.416,0.321},
    {0.457,0.46,0.406},{0.457,0.457,0.61},{0.457,0.61,0.61}} "ENU dimensions in a flight-aligned frame";

  function blocks "Quarter-turn landings joined to full width stair flights"
    input Integer n;
    input Real rise;
    input Real run;
    input Real width;
    input Real depth;
    input Real span;
    input Integer turns;
    input Integer side "Positive for left, negative for right";
    input Boolean alternate;
    output Real boxes[n+turns+1,7];
  protected
    Integer dx;
    Integer dy;
    Integer k;
    Integer d;
    Integer previous;
    Real east;
    Real north;
    Real pad;
  algorithm
    boxes := zeros(n+turns+1,7);
    dx := 1;
    dy := 0;
    east := 0;
    north := 0;
    k := 0;
    pad := width+0.32;
    for i in 1:n loop
      boxes[i+k,:] := {east+dx*run/2,north+dy*run/2,i*rise/2,
        (abs(dx)*run+abs(dy)*width)/2,(abs(dy)*run+abs(dx)*width)/2,i*rise/2,0};
      east := east+dx*run;
      north := north+dy*run;
      if k<turns and i==div(n*(k+1),turns+1) then
        east := east+dx*pad/2;
        north := north+dy*pad/2;
        k := k+1;
        boxes[i+k,:] := {east,north,i*rise/2,pad/2,pad/2,i*rise/2,0};
        d := if alternate and k==2 then -side else side;
        previous := dx;
        dx := -d*dy;
        dy := d*previous;
        east := east+dx*pad/2;
        north := north+dy*pad/2;
      end if;
    end for;
    boxes[n+turns+1,:] := {east+dx*depth/2,north+dy*depth/2,n*rise/2,
      (abs(dx)*depth+abs(dy)*span)/2,(abs(dy)*depth+abs(dx)*span)/2,n*rise/2,0};
  end blocks;

  function elevation "Coordinates and half-widths of the actual axis-aligned ECS solids"
    input Real east;
    input Real north;
    input Real dimensions[:];
    output Real height;
  algorithm
    height := 0;
    for i in 1:div(size(dimensions,1),5) loop
      if abs(east-dimensions[5*i-4])<=dimensions[5*i-1]+1e-10 and
         abs(north-dimensions[5*i-3])<=dimensions[5*i]+1e-10 then
        height := max(height,2*dimensions[5*i-2]);
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>Pack each axis-aligned solid as five values in metres, giving centre east, north and
height, then the east and north half extents. The calculation assumes the base is at
zero and takes twice the centre height as the top.</p>
<p>Where footprints overlap the highest top wins. Points outside every footprint return
zero.</p>
</html>"));
  end elevation;
  annotation(Documentation(info="<html>
<p>In local east, north, up coordinates the first riser starts at east zero. The
reference carton measures 0.40 by 0.48 by 0.36 m and has mass 10 kg. Its pickup point
is on the landing. The destination is on the floor.</p>
<p><a href=\"modelica://RumPakStd.Worlds.MovingCompany.Layout.blocks\">blocks</a> builds
stair solids and quarter-turn landings. A positive side selects left turns and a
negative side selects right turns.</p>
</html>"));
end Layout;
