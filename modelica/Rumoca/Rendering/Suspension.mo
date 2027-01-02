// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Suspension "Approximate Golden Gate suspension structure, local metres above water"
  model Alignment "Pinned OSM bridge relation and two straight control points on its west side"
    output Real area,item,longitude,latitude,road,heading;
  protected
    constant Real rad=0.017453292519943295;
  equation
    // Relation 451971, type=bridge, wikidata=Q44440, ele=75. Way 537838948.
    area=451971*2+1;
    item=44440;
    road=75;
    longitude=-122.478611111;
    latitude=37.819722222;
    heading=atan2((-122.4792839+122.4775912)*cos(latitude*rad),37.8254838-37.8109961);
  end Alignment;

  model Approach "Start over open water facing the middle of a mapped span"
    input Real side,axis;
    output Real east,north,height,heading;
  equation
    heading=axis+noEvent(if side>0 then 1.5707963267948966 else 4.71238898038469);
    east=-2600*sin(heading);
    north=-2600*cos(heading);
    height=34;
  end Approach;

  model BayWater "Open tidal water at the Golden Gate"
    output Real radius(unit="m"),east(unit="m/s"),north(unit="m/s"),bend(unit="1/m"),shelter;
    output Real red,green,blue,roughness;
  equation
    radius=40000;
    east=.91;
    north=.08;
    // WaterReflection models a river bend as east=bend*north^2. The sea
    // has no channel axis, so the current stays uniform across the bay.
    bend=0;
    shelter=.22;
    red=.034;
    green=.14;
    blue=.173;
    roughness=.19;
  end BayWater;

  model Channel "Seabed and water contact at a mapped marine crossing"
    input Real east,north,axis,regional,localHeight;
    output Real bed,surface;
  protected
    Real weight,along,across,ground;
  equation
    weight=min(1,max(0,(4350-max(abs(east),abs(north)))/600));
    along=east*sin(axis)+north*cos(axis);
    across=east*cos(axis)-north*sin(axis);
    ground=weight*localHeight+(1-weight)*regional;
    bed=noEvent(if abs(along)<950 and abs(across)<95 then -4
        elseif ground<0.6 then -2 else ground);
    surface=max(0,bed);
  end Channel;

  model Station "Stations measured from midspan, positive toward Marin"
    input Real index,road;
    output Real halfCount,station,height,cable,tower,anchor,bent,lighting,suspended,hanger;
    output Real roadRun,cableRun "Bays per collision box to stay within the local page";
  protected
    Real k,s,u,v;
  equation
    halfCount=90;
    k=abs(index);
    s=noEvent(if k<=42 then k*640/42 elseif k<=65 then 640+(k-42)*343/23
              else 983+(k-65)*385.5/25);
    station=noEvent(if index<0 then -s else s);
    height=road+1.4-1.4*(s/640)^2-0.012*max(0,s-983);
    u=min(1,s/640);
    v=max(0,(s-640)/343);
    cable=noEvent(if k<=42 then road+9+(224-road-9)*u^2
             else 224+(road-2-224)*v-26*v*(1-v));
    tower=noEvent(if abs(k-42)<0.5 then 1 else 0);
    anchor=noEvent(if abs(k-65)<0.5 then 1 else 0);
    bent=noEvent(if k>65 and abs(k-5*floor(k/5))<0.5 then 1 else 0);
    lighting=noEvent(if abs(k-4*floor(k/4))<0.5 then 1 else 0);
    suspended=noEvent(if index>=-65 and index<65 then 1 else 0);
    hanger=noEvent(if k<65 and tower<0.5 then 1 else 0);
    roadRun=noEvent(if index<halfCount and abs(k-3*floor(k/3))<0.5 then 3 else 0);
    cableRun=noEvent(if suspended<0.5 then 0 elseif index< -64.5 or index>63.5 then 1
                     elseif abs(k-2*floor(k/2))<0.5 then 2 else 0);
  end Station;

  model Point "Resolve one member endpoint in the station's moving frame"
    input Real frame,x,y,z,second,station,run,height,slope,cable,rise;
    input Real tower,anchor,bent,lighting,suspended,hanger;
    output Real visible,along,across,elevation;
  equation
    visible=noEvent(if frame<1.5 then (if run>0 then 1 else 0)
                  elseif frame<2.5 then suspended elseif frame<4.5 then hanger
                  elseif frame<5.5 then lighting elseif frame<6.5 then tower
                  elseif frame<7.5 then anchor else bent);
    along=station+x*noEvent(if frame<2.5 then run else 1);
    across=y;
    elevation=noEvent(if frame<1.5 then height+x*slope+z
                       elseif frame<2.5 then cable+x*rise+z
                       elseif frame<3.5 then (if second>0.5 then cable else height)+z
                       elseif frame<4.5 then cable+z
                       elseif frame<5.5 then height+z
                       elseif frame>7.5 and abs(z)<0.001 then height-0.9
                       else z);
  end Point;

  model Members "Repeated steelwork and architectural details"
    // Frame, finish, mirror, start xyz, end xyz, width, height, solid, facets.
    // X is a fraction along one bay for deck members, metres for pier members.
    // The two heights are relative to the road, hanging cable or fixed datum.
    parameter Real parts[:,13]=[
       1,0,0, 0,0,-4.6,1,0,-4.6,27,9.3,1,0;
       1,3,0, 0,0,-0.47,1,0,-0.47,27,0.9,0,0;
       1,4,0, 0,0,0,1,0,0,19,0.06,0,0;
       1,5,1, 0,9.17,0.041,1,9.17,0.041,0.14,0.02,0,0;
       1,5,1, 0.04,6.27,0.041,0.38,6.27,0.041,0.14,0.02,0,0;
       1,5,1, 0.04,3.15,0.041,0.38,3.15,0.041,0.14,0.02,0,0;
       1,6,1, 0,0.27,0.041,1,0.27,0.041,0.11,0.02,0,0;
       1,3,0, 0,0,0.36,1,0,0.36,0.26,0.69,0,0;
       1,3,1, 0,11.51,0.08,1,11.51,0.08,3.96,0.22,0,0;
       1,1,1, 0,9.62,0.62,1,9.62,0.62,0.24,0.6,0,0;
       1,1,1, 0,13.25,1.43,1,13.25,1.43,0.19,0.16,0,0;
       1,2,1, 0,13.25,0.68,1,13.25,0.68,0.13,0.12,0,0;
       1,1,1, 0,13.25,0.15,0,13.25,1.45,0.18,0.17,0,0;
       1,1,1, 0.5,13.25,0.15,0.5,13.25,1.45,0.18,0.17,0,0;
       1,1,1, 0,12.94,-0.63,1,12.94,-0.63,1.04,1.12,0,0;
       1,1,1, 0,11.32,-8.8,1,11.32,-8.8,0.96,0.97,0,0;
       1,2,1, 0,11.32,-0.88,0,11.32,-8.65,0.56,0.5,0,0;
       1,1,1, 0,11.32,-8.72,0.5,11.32,-0.8,0.56,0.47,0,0;
       1,1,1, 0.5,11.32,-0.8,1,11.32,-8.72,0.56,0.47,0,0;
       1,2,0, 0,-11.5,-8.76,0,11.5,-8.76,0.76,0.72,0,0;
       1,2,1, 0,11.1,-8.2,1,-11.1,-8.2,0.27,0.32,0,0;
       2,0,1, 0,10.1,0,1,10.1,0,0.92,0.92,1,0;
       2,1,1, 0,10.1,0,1,10.1,0,0.92,0.92,0,10;
       3,1,1, 0,10.1,0.8,0,10.1,0,0.125,0.125,0,4;
       4,2,1, 0,10.1,-0.1,0,10.1,0.1,1.22,1.22,0,0;
       5,2,1, 0,9.82,0.45,0,9.82,7.45,0.2,0.2,0,0;
       5,1,1, 0,9.82,7.38,0,8.6,8.14,0.14,0.16,0,0;
       5,7,1, 0,8.71,8.1,0,8.08,8.1,0.36,0.2,0,0;
       6,3,0, 0,-29,2,0,29,2,30,6,1,0;
       6,8,0, 0,-25,7,0,25,7,25,5,1,0;
       6,3,0, 0,-22,10,0,22,10,21,2,1,0;
       6,1,1, 0,15,11,0,15,72,10.4,7.1,1,0;
       6,1,1, 0,14.3,72,0,14.3,116,8.8,5.9,1,0;
       6,1,1, 0,13.65,116,0,13.65,163,7.9,5.1,1,0;
       6,0,1, 0,13,163,0,13,227,6.8,5.2,1,0;
       6,1,1, 0,13.15,163,0,13.15,218,6.8,4.35,0,0;
       6,1,1, 0,12.7,218,0,12.7,225.3,5.8,4.6,0,0;
       6,9,1, 0,12.7,225.3,0,12.7,227,4.8,3.8,0,0;
       6,1,0, 0,-14,34,0,14,34,9.2,7,1,0;
       6,2,0, 0,-14,68,0,14,68,9.2,8,1,0;
       6,1,0, 0,-14,112,0,14,112,8.0,6.3,1,0;
       6,1,0, 0,-13.5,146,0,13.5,146,7.45,5.9,1,0;
       6,1,0, 0,-13,175,0,13,175,6.9,5.4,1,0;
       6,1,0, 0,-13,199,0,13,199,6.3,5.1,1,0;
       6,1,0, 0,-13,218,0,13,218,6.0,5.1,1,0;
       6,2,1, 0,10.1,218,0,10.1,224.1,6.5,1.85,0,0;
       6,9,1, 0,12.7,226,0,12.7,227.4,1.2,1.2,0,8;
       7,0,1, 0,14,0,0,14,84,25,6.7,1,0;
       7,3,1, 0,14,0,0,14,81,25,6.7,0,0;
       7,8,0, 0,-18,50,0,18,50,32,29,1,0;
       7,3,0, 0,-18,65,0,18,65,29,2,1,0;
       7,8,1, 0,14,81,0,14,84,19,5.8,0,0;
       8,8,1, 0,9,-1,0,9,57,6.2,5,1,0;
       8,3,0, 0,-13,57,0,13,57,7.2,5.4,1,0;
       8,1,1, 0,9,59,0,9,0,5.8,3.8,1,0;
       6,9,1, 4.43,12.1,72,4.43,12.1,116,0.34,0.6,0,0;
       6,9,1, -4.43,12.1,72,-4.43,12.1,116,0.34,0.6,0,0;
       6,9,1, 4.0,11.8,116,4.0,11.8,163,0.34,0.6,0,0;
       6,9,1, -4.0,11.8,116,-4.0,11.8,163,0.34,0.6,0,0;
       6,9,1, 3.43,11.7,163,3.43,11.7,218,0.34,0.6,0,0;
       6,9,1, -3.43,11.7,163,-3.43,11.7,218,0.34,0.6,0,0];
    // Linear red-orange paint, shaded steel, stone, asphalt, paint, luminaire.
    parameter Real colors[:,3]=[
      0.68,0.066,0.025;0.36,0.026,0.013;0.48,0.44,0.39;0.109,0.114,0.122;
      0.91,0.90,0.81;0.95,0.57,0.027;0.91,0.80,0.55;0.31,0.29,0.27;0.88,0.114,0.044];
    output Real count,tints;
  equation
    count=size(parts,1);
    tints=size(colors,1);
  end Members;
  annotation(Documentation(info="<html>
<p><code>Alignment</code> fixes the bridge placement using two surveyed control points. The
structural outline uses local metres above water and is intended as a visual approximation,
with no structural load calculation.</p>
</html>"));
end Suspension;
