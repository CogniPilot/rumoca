// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Courthouse "Limestone civic cross with a drum, clock tower and lantern"
  model Survey "Measure the crown independently of the broad roof used by normal tier extraction"
    input Real distance,span;
    output Real band;
  protected
    Real r;
  equation
    r=distance/max(1,span);
    band=noEvent(if r<0.038 then 1 elseif r<0.065 then 2
      elseif r>=0.09 and r<0.114 then 3 elseif r>=0.16 and r<0.30 then 4 else 0);
  end Survey;

  model Fit "A tapered, centred crown on a nearly square recessed civic plan"
    input Real civic,width,depth,area,holeCount,peak,shoulder,drum,terrace,support;
    output Real accepted,height,rise;
  protected
    Real span,coverage;
  equation
    span=min(width,depth);
    coverage=area/max(1,width*depth);
    accepted=noEvent(if civic>0 and holeCount<0.5 and span>=35 and span<=75
      and max(width,depth)<1.18*span and coverage>0.55 and coverage<0.9
      and support>=3 and terrace>0.25*span and terrace<0.6*span
      and drum>terrace+0.17*span and shoulder>drum+0.07*span
      and peak>shoulder+0.05*span and peak<1.65*span then 1 else 0);
    // Keep even a sparse apex within the range supported by the two dialStart bands.
    height=min(peak,shoulder+1.8*(shoulder-drum));
    rise=height-terrace;
  end Fit;

  model Mapped "Estimate a vaulted civic structure only on a compatible mapped plan"
    input Real width,depth,area,measured,storeys,roofRise;
    output Real accepted,height,rise,partArea;
  protected
    Real span,coverage,terrace;
  equation
    span=min(width,depth);
    coverage=area/max(1,width*depth);
    // Public maps may describe the main roof or the whole structure.
    // Scale the crown independently when just the main roof was measured.
    terrace=noEvent(if measured>0 and roofRise>0 then measured-roofRise
      elseif measured>0 and measured<0.65*span then measured
      elseif storeys>0 then 4.4*storeys else span*22/53);
    height=noEvent(if measured>=0.65*span or roofRise>0 then max(measured,terrace+roofRise)
      else terrace+span*37/53);
    rise=height-terrace;
    partArea=0.15*area;
    accepted=noEvent(if span>=35 and span<=75 and max(width,depth)<1.18*span
      and coverage>0.55 and coverage<0.9 and abs(roofRise)>0
      and terrace>0.25*span and terrace<0.6*span and rise>0.29*span
      and height<1.65*span then 1 else 0);
  end Mapped;

  model Contacts "Conservative shells for the porticoes, clock tower and lantern"
    input Real width,depth,height,rise,index;
    output Real count,halfWidth,halfDepth,bottom,top;
  protected
    Real scale,terrace;
  equation
    count=4;
    scale=min(width,depth)/53;
    terrace=height-rise;
    halfWidth=noEvent(if index<1.5 then width/2 elseif index<2.5 then 8*scale
      elseif index<3.5 then 5.4*scale else 2.7*scale);
    halfDepth=noEvent(if index<1.5 then depth/2 else halfWidth);
    bottom=noEvent(if index<1.5 then 0 elseif index<2.5 then terrace
      elseif index<3.5 then terrace+17*rise/37 else terrace+28*rise/37);
    top=noEvent(if index<1.5 then terrace+7*rise/37 elseif index<2.5 then terrace+17*rise/37
      elseif index<3.5 then terrace+28*rise/37 else height);
  end Contacts;

  model Orders "Reference sections in metres for a 53 m square plan, terrace 22 m, summit 59 m"
    // Frame: 0 rotunda, 1 four fronts, 2 each surveyed wall, 3 each window bay.
    // Detail, shape (box, octagon, round, arch, clock, pediment, dome),
    // finish, lateral, outward, bottom, half-width, half-depth, height,
    // upper/lower ratio, count, lateral pitch, rise per repeat.
    // The four porticoes, arched bays and ribbed lantern follow the
    // Tippecanoe County Court House National Register nomination, section 7.
    parameter Real parts[:,14]=[
      // Octagonal drum and recessed niches under the four clock faces.
      0,0,1,0, 0,0,20, 7.2,7.2,12.15, 1,1,0,0;
      0,0,1,1, 0,0,24.8, 7.65,7.65,.55, 1,1,0,0;
      0,0,1,1, 0,0,31.4, 7.26,7.26,.9, 1.085,1,0,0;
      0,0,1,2, 0,0,32.3, 7.83,7.83,.2, 1,1,0,0;
      0,0,1,1, 0,0,32.5, 7.83,7.83,.5, 1,1,0,0;
      1,0,3,5, 0,6.69,25.7, 1.25,.06,4.8, 1,1,0,0;
      1,1,3,6, 0,6.77,25.7, 1.02,.06,4.54, 1,1,0,0;
      1,1,2,1, 0,6.89,25.72, .66,.39,2.58,.55,1,0,0;
      1,1,2,1, 0,6.89,28.3, .30,.29,.60,.8,1,0,0;
      1,1,1,1, -2.14,6.69,25.35, .32,.32,6.1, .86,2,4.28,0;
      0,0,1,0, 0,0,33, 6.37,6.37,5.12, 1,1,0,0;
      1,0,4,1, 0,5.94,35.54, 1.93,.10,0, 1,1,0,0;
      1,1,1,1, -2.15,5.93,33, .23,.23,5.05, .82,2,4.30,0;
      0,0,1,1, 0,0,37.98, 6.45,6.45,.65, 1.115,1,0,0;
      0,0,2,2, 0,0,38.63, 6.25,6.25,.22, 1,1,0,0;
      0,0,2,1, 0,0,38.85, 6.36,6.36,.54, 1,1,0,0;
      // Painted cast iron dome, lantern, pedestal and robed finial.
      0,0,6,7, 0,0,39.39, 5.32,5.32,11.13,.36,1,0,0;
      0,0,2,1, 0,0,50.42, 2.03,2.03,.74, 1.27,1,0,0;
      0,0,2,1, 0,0,51.16, 2.59,2.59,.37, 1,1,0,0;
      0,0,1,2, 0,0,51.53, 1.53,1.53,1.53, 1,1,0,0;
      1,0,1,1, -.56,1.32,51.53, .15,.15,1.55, 1,2,1.12,0;
      0,0,1,1, 0,0,53.06, 1.91,1.91,.38, 1,1,0,0;
      0,0,1,1, 0,0,53.44, 1.45,1.45,1.15, .68,1,0,0;
      0,0,1,1, 0,0,54.58, 1.09,1.09,.22, 1,1,0,0;
      0,0,2,7, 0,0,54.8, .82,.73,2.36, .54,1,0,0;
      0,0,2,7, 0,0,57.16, .45,.36,1, 1.31,1,0,0;
      0,0,2,7, 0,0,58.16, .36,.35,.84, .7,1,0,0;
      0,1,1,7, -.65,.06,56.35, .16,.18,1.73, 1.21,1,0,0;
      0,1,1,7, .65,.18,57.20, .21,.20,.94, 1,1,0,0;
      // Slate mansards on the wings with pairs of capped corner cupolas.
      1,0,0,3, 0,17.7,18.45, 12.75,8.68,3.58,.84,1,0,0;
      1,0,0,2, 0,17.7,22.03, 10.88,7.41,.26,1,1,0,0;
      1,0,0,3, -9.42,22.72,18.48, 3.37,3.41,4.9,.61,2,18.84,0;
      1,0,0,3, -9.42,22.72,23.38, 2.06,2.08,1.71,.45,2,18.84,0;
      1,0,0,1, -9.42,22.72,25.09, 1.11,1.11,.37,1,2,18.84,0;
      1,0,0,2, -9.42,22.72,25.46, .77,.77,1.1,1,2,18.84,0;
      1,0,0,1, -9.42,22.72,26.56, .97,.97,.32,1,2,18.84,0;
      1,0,1,3, -9.42,22.72,26.88, .88,.88,1.84,.06,2,18.84,0;
      // Classical porches, steps, capitals and pediments.
      1,0,0,0, 0,29.27,-.42, 5.7,2.87,.62,1,1,0,0;
      1,0,0,1, 0,30.12,.15, 5.7,1.95,.22,1,16,0,.205;
      1,0,0,0, 0,26.1,-.23, 6.79,2.05,3.3,1,1,0,0;
      1,0,0,1, 0,26.32,3.07, 6.98,2.16,.38,1,1,0,0;
      1,0,3,6, 0,26.64,3.45, 2.24,.30,5.38,1,1,0,0;
      1,0,3,4, 0,26.98,3.47, 1.91,.05,4.94,1,1,0,0;
      1,1,0,5, 0,27.07,3.47, .08,.05,4.94,1,1,0,0;
      1,1,0,1, -5.38,27.63,3.45, .81,.81,.56,1,4,3.587,0;
      1,0,2,0, -5.38,27.63,3.45, .65,.65,13.89,.76,4,3.587,0;
      1,0,2,1, -5.38,27.63,17.34, .58,.58,.74,1.45,4,3.587,0;
      1,0,0,1, 0,26.65,18.08, 7.08,2.18,.73,1,1,0,0;
      1,0,5,0, 0,26.65,18.81, 7.14,2.18,3.38,1,1,0,0;
      1,0,5,2, 0,28.86,19.05, 6.52,.06,2.87,1,1,0,0;
      1,0,5,1, 0,28.94,19.22, 5.69,.05,2.42,1,1,0,0;
      1,1,0,1, -6.55,28.81,17.87, .155,.23,.33,1,21,.655,0;
      // Continuous wall courses on the surveyed polygon. Negative widths span a whole edge.
      2,0,0,2, 0,.015,-.22, -1,.09,3.34,1,1,0,0;
      2,0,0,1, 0,.024,3.12, -1,.29,.33,1,1,0,0;
      2,0,0,1, 0,.04,8.86, -1,.37,.48,1,1,0,0;
      2,0,0,1, 0,.05,17.51, -1,.43,.49,1,1,0,0;
      2,0,0,1, 0,.06,18.00, -1,.67,.48,1,1,0,0;
      2,1,0,2, 0,.043,3.72, -1,.05,.047,1,9,0,.574;
      // Paired glazing, recessed fanlight, cornice consoles and pilasters.
      3,1,0,4, 0,.16,.38, .79,.09,1.98,1,1,0,0;
      3,0,3,4, 0,.14,4.11, .96,.05,4.02,1,1,0,0;
      3,1,0,5, 0,.23,4.11, .055,.055,3.96,1,1,0,0;
      3,1,0,1, 0,.16,3.95, 1.11,.21,.16,1,1,0,0;
      3,0,3,2, 0,.12,9.97, 1.56,.08,6.99,1,1,0,0;
      3,0,3,1, 0,.22,9.97, 1.37,.07,6.79,1,1,0,0;
      3,0,3,4, 0,.31,10.10, 1.17,.045,6.46,1,1,0,0;
      3,1,3,5, -.57,.39,10.12, .55,.04,5.47,1,2,1.14,0;
      3,1,3,4, -.57,.44,10.14, .45,.03,5.30,1,2,1.14,0;
      3,0,0,1, 0,.44,10.10, .074,.08,5.19,1,1,0,0;
      3,1,0,1, 0,.45,12.92, 1.19,.08,.14,1,1,0,0;
      3,1,0,1, 0,.20,9.82, 1.58,.33,.16,1,1,0,0;
      3,0,1,0, -1.78,.27,9.34, .29,.29,7.53,.86,1,0,0;
      3,1,1,1, -1.78,.27,16.87, .33,.33,.64,1.51,1,0,0;
      3,1,0,0, -1.63,.54,17.74, .16,.31,.30,1,5,.805,0];
    output Real count;
  equation
    count=size(parts,1);
  end Orders;

  model Layout "Proportion the mapped street front to the measured terrace"
    input Real length,terrace,near;
    output Real eaves,bays,wallDrop,resolution,ribs;
  equation
    eaves=terrace*18.48/22;
    bays=noEvent(if length<3.6 then 0 else floor(length/4.36+0.5));
    wallDrop=0.22;
    resolution=noEvent(if near>0 then 12 else 6);
    ribs=noEvent(if near>0 then 24 else 12);
  end Layout;

  model Member "Scale stonework to the parcel and scale the tower independently above the terrace"
    input Real width,depth,terrace,rise,wallLength,frame,lateral,outward,bottom,a,b,h,copyIndex,dx,dz;
    output Real x,y,z,rx,ry,height;
  protected
    Real sx,sy,pitch,low,high,offset;
  equation
    sx=noEvent(if frame>1.5 then 1 elseif frame<0.5 then min(width,depth)/53 else width/53);
    sy=noEvent(if frame>1.5 then 1 elseif frame<0.5 then sx else depth/53);
    pitch=copyIndex*dz;
    low=bottom+pitch;
    high=low+h;
    offset=noEvent(if dz>0 and frame>0.5 and frame<1.5 then -0.25*copyIndex else 0);
    x=(lateral+copyIndex*dx)*sx;
    y=(outward+offset)*sy;
    z=min(22,low)*terrace/22+max(0,low-22)*rise/37;
    rx=noEvent(if a<0 then 0.5*wallLength else a*sx);
    ry=b*sy;
    height=min(22,high)*terrace/22+max(0,high-22)*rise/37-z;
  end Member;

  model Dome "Cast iron ribs on a tall curved cap, sampled by horizontal parallels"
    input Real parallel,meridian,steps,ribs,taper;
    output Real x,y,z;
  protected
    Real theta,r,fillet;
  equation
    z=parallel/steps;
    theta=6.283185307179586*meridian/(ribs*4);
    fillet=max(0,cos(ribs*theta));
    r=1-(1-taper)*(0.23*z+0.77*z*z)+0.024*fillet;
    x=r*cos(theta);
    y=r*sin(theta);
  end Dome;

  model Dial "Dark chapter marks and hands on ivory enamel"
    input Real index;
    output Real count,angle,dialStart,dialEnd,halfWidth,ink;
  equation
    count=15;
    angle=noEvent(if index<12 then index*0.5235987755983 elseif index<12.5 then -1.0472 else 0.95993);
    dialStart=noEvent(if index<12 then .68 elseif index>13.5 then -.078 else -.12);
    dialEnd=noEvent(if index<12 then .88 elseif index<12.5 then .56 elseif index>13.5 then .078 else .82);
    halfWidth=noEvent(if index<12 then .034 elseif index<12.5 then .049 elseif index>13.5 then .078 else .03);
    ink=5;
  end Dial;

  model Finish "Linear reflectance of Bedford limestone, slate, bronze, sash and painted iron"
    input Real kind;
    output Real red,green,blue,glass;
  equation
    red=noEvent(if kind<0.5 then .56 elseif kind<1.5 then .78 elseif kind<2.5 then .34
      elseif kind<3.5 then .102 elseif kind<4.5 then .043 elseif kind<5.5 then .021 elseif kind<6.5 then .165 else .86);
    green=noEvent(if kind<0.5 then .488 elseif kind<1.5 then .707 elseif kind<2.5 then .292
      elseif kind<3.5 then .114 elseif kind<4.5 then .078 elseif kind<5.5 then .016 elseif kind<6.5 then .031 else .82);
    blue=noEvent(if kind<0.5 then .39 elseif kind<1.5 then .579 elseif kind<2.5 then .238
      elseif kind<3.5 then .125 elseif kind<4.5 then .108 elseif kind<5.5 then .012 elseif kind<6.5 then .023 else .73);
    glass=noEvent(if kind>3.5 and kind<4.5 then 1 else 0);
  end Finish;
  annotation(Documentation(info="<html>
<p><code>Survey</code> classifies samples in bands of distance relative to the building span.
The separate crown fit helps retain a narrow clock tower when the main roof occupies most of
the measured area.</p>
</html>"));
end Courthouse;
