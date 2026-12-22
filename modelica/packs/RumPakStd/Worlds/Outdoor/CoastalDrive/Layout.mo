within RumPakStd.Worlds.Outdoor.CoastalDrive;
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
    if abs(east)<=RumPakStd.Worlds.Outdoor.City.Layout.avenueHalfSpan and abs(north)<=RumPakStd.Worlds.Outdoor.City.Layout.sideStreetHalfSpan then
      height := RumPakStd.Worlds.Outdoor.City.Layout.elevation(east,north);
    end if;
  end elevation;
end Layout;
