// SPDX-License-Identifier: Apache-2.0
within Rumoca.Geodesy;
package LocalMap "Small-area equirectangular maps and Web Mercator imagery"
  constant Real pi=atan2(0,-1);
  constant Real degree=pi/180;
  constant Real meanRadius(unit="m")=6371008.8 "IUGG mean Earth radius used for local imagery";

  model GeoLabel "Unsigned degrees with hemisphere and precision selected by display role"
    input Real latitude,longitude,marker,precision,markerPrecision;
    output Real lat,lon,south,west,decimals,separator;
  equation
    lat=abs(latitude);
    lon=abs(longitude);
    south=noEvent(if latitude<0 then 1 else 0);
    west=noEvent(if longitude<0 then 1 else 0);
    decimals=noEvent(if marker>0 then markerPrecision else precision);
    separator=noEvent(if marker>0 then 1 else 0);
  end GeoLabel;

  model GeoPoint "Local east and north in metres to geographic degrees"
    input Real latitude0,longitude0,east,north;
    output Real latitude,longitude;
  equation
    latitude=latitude0+north/meanRadius/degree;
    longitude=longitude0+east/(meanRadius*cos(latitude0*degree))/degree;
  end GeoPoint;

  model GeoOffset "Inverse projection about the same tangent point, allowing an unwrapped longitude"
    input Real latitude0,longitude0,latitude,longitude;
    output Real east,north;
  equation
    east=(longitude-longitude0)*degree*meanRadius*cos(latitude0*degree);
    north=(latitude-latitude0)*degree*meanRadius;
  end GeoOffset;

  model TileZoom "Select the coarsest zoom meeting the map's metres per pixel"
    input Real latitude,metresPerPixel,minimum,maximum;
    output Real zoom,span;
  protected
    Real ratio,lower,resolved;
  equation
    ratio=2*pi*meanRadius/256*cos(latitude*degree)/max(metresPerPixel,1e-6);
    lower=noEvent(floor(log(max(1,ratio))/log(2)));
    resolved=noEvent(if 2^lower<ratio then lower+1 else lower);
    zoom=max(minimum,min(maximum,resolved));
    span=2^zoom;
  end TileZoom;

  model TileIndex "Mercator tile column and row before longitude wrapping"
    input Real latitude,longitude,span;
    output Real column,row;
  protected
    Real angle,stretch;
  equation
    angle=min(pi/2,max(-pi/2,latitude*degree));
    stretch=(1+sin(angle))/max(1e-16,cos(angle));
    column=noEvent(floor((longitude+180)/360*span));
    row=noEvent(floor((1-log(max(1e-16,stretch))/pi)/2*span));
  end TileIndex;

  model TileWindow "Bound requests before clipping the rows to the available polar coverage"
    input Real x0,y0,x1,y1,span;
    output Real firstRow,rows,count;
  protected
    Real requests;
  equation
    requests=(x1-x0+1)*(y1-y0+1);
    firstRow=max(0,y0);
    rows=max(0,min(span-1,y1)-firstRow+1);
    count=noEvent(if requests>400 then 0 else max(0,x1-x0+1)*rows);
  end TileWindow;

  model TileCell "Column-major enumeration, wrapped image addresses and continuous map edges"
    input Real slot,x0,firstRow,rows,span;
    output Real column,row,west,east,north,south;
  protected
    Real advance,x,upper,lower;
  equation
    advance=noEvent(floor(slot/max(1,rows)));
    x=x0+advance;
    column=x-span*noEvent(floor(x/span));
    row=firstRow+slot-advance*rows;
    west=x/span*360-180;
    east=(x+1)/span*360-180;
    upper=pi*(1-2*row/span);
    lower=pi*(1-2*(row+1)/span);
    north=atan2((exp(upper)-exp(-upper))/2,1)/degree;
    south=atan2((exp(lower)-exp(-lower))/2,1)/degree;
  end TileCell;
  annotation(Documentation(info="<html>
<a href=\"modelica://Rumoca.Geodesy.LocalMap.GeoPoint\">GeoPoint</a> and <a href=\"modelica://Rumoca.Geodesy.LocalMap.GeoOffset\">GeoOffset</a> relate local metres to degrees on a small equirectangular map. Both use a mean radius of 6371008.8 m and the cosine of the origin latitude. Avoid polar origins, where longitude becomes ill-conditioned. The tile functions use Web Mercator coordinates.
</html>"));
end LocalMap;
