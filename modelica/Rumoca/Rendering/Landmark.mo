// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Landmark "Stable landmark registration, independent of language and display labels"
  model Catalog "Q number, OSM area, longitude, latitude, tolerance in metres and geometry provider"
    // Area encoding matches OSM extract ids: twice the way id, twice plus one for relations.
    // Wikidata coordinate and identity sources are listed in rumoca-terrain/README.md.
    // Provider zero is pending geometry, one is a fitted civic crown, two is suspension.
    parameter Real entries[:,6]=[
      44440,  903943,   -122.478611111,37.819722222,250,2;
      9202,   65930824,  -74.044425278,40.689209167, 60,0;
      7808868,566547168, -86.893888889,40.418888889, 65,1];
    output Real count;
  equation
    count=size(entries,1);
  end Catalog;

  model Match "A supplied Wikidata id must agree, even for a known OSM element"
    input Real area,item "OSM area and Q number of the candidate, zero if unknown";
    input Real east,north "Candidate centroid in EPSG:3857 metres";
    input Real osm,wikidata,longitude,latitude,tolerance "Catalog reference";
    output Real accepted;
  protected
    constant Real rad=0.017453292519943295;
    constant Real radius=6378137;
    Real dx,dy,scale,identity;
  equation
    scale=cos(latitude*rad);
    dx=(east-radius*longitude*rad)*scale;
    dy=(north-radius*log(tan((90+latitude)*rad/2)))*scale;
    identity=noEvent(if item>0.5 then abs(item-wikidata) else abs(area-osm));
    accepted=noEvent(if identity<0.5 and dx*dx+dy*dy<=tolerance*tolerance then 1 else 0);
  end Match;

  model Owner "Half-open west to east and north to south, including the outer map edge"
    input Real u,v,side;
    output Real x,y;
  equation
    x=noEvent(min(side-1,max(0,floor(u*side))));
    y=noEvent(min(side-1,max(0,floor(v*side))));
  end Owner;

  model Level "A complete collision proxy and an available visual variant precede replacement"
    input Real requested,coarse,fine,collision;
    output Real selected "Zero keeps ordinary terrain generation";
  equation
    selected=noEvent(if requested<2 or collision<0.5 then 0
                     elseif requested>=3 and fine>0.5 then 3
                     elseif coarse>0.5 then 2 else 0);
  end Level;
  annotation(Documentation(info="<html>
<p>The six catalog columns contain the Wikidata number, encoded OpenStreetMap area, longitude,
latitude, tolerance in metres and provider. Pass candidate centroids in EPSG:3857 metres to
<code>Match</code>. A conflicting supplied Wikidata identifier rejects the match.</p>
</html>"));
end Landmark;
