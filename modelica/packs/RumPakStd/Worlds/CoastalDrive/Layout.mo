within RumPakStd.Worlds.CoastalDrive;
package Layout "Shared terrain dimensions in local east, north and up metres"
  constant Real coastBase=158;
  constant Real coastAmplitude=40;
  constant Real coastWavelength=235;
  constant Real hillStart=55;
  constant Real hillRamp=285;
  constant Real hillHeight=17;
  constant Real beachWidth=31;
  constant Real beachSlope=0.052;
  constant Real seaLevel=-0.5;

  function shoreEast "East coordinate of the coast at zero elevation"
    input Real north;
    output Real east;
  algorithm
    east := coastBase + coastAmplitude*sin(north/coastWavelength);
  end shoreEast;

  function elevation "Analytic terrain sampled by both the world and the tile builder"
    input Real east, north;
    output Real height;
  protected
    Real shore, inland, t, roll;
  algorithm
    shore := shoreEast(north);
    inland := min(1,max(0,(shore-east-beachWidth)/132));
    t := min(1,max(0,(north-hillStart)/hillRamp));
    roll := 0.62+0.38*sin((north-100)/240);
    height := hillHeight*roll*t*t*(3-2*t)*inland*inland*(3-2*inland)
      +max(-4,min(0,(shore-east)*beachSlope));
    if abs(east)<=RumPakStd.Worlds.City.Layout.avenueHalfSpan and abs(north)<=RumPakStd.Worlds.City.Layout.sideStreetHalfSpan then
      height := RumPakStd.Worlds.City.Layout.elevation(east,north);
    end if;
  end elevation;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.CoastalDrive.Layout.shoreEast\">shoreEast</a>
gives the east coordinate of the zero-height contour in metres. At north zero it
passes through east 158 m. The water level is lower, at −0.5 m.</p>
<p><a href=\"modelica://RumPakStd.Worlds.CoastalDrive.Layout.elevation\">elevation</a>
combines inland hills and an offshore slope. Inside the downtown rectangle it uses
<a href=\"modelica://RumPakStd.Worlds.City.Layout.elevation\">elevation</a> so both
worlds share the street surface.</p>
</html>"));
end Layout;
