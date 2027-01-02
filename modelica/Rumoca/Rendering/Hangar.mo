// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Hangar "Airfield buildings from mapped use, shape and aircraft access"
  model Access "Rank walls by their connection to mapped pavement"
    input Real width,apron,taxiway "Wall width and distances from its outer face in metres";
    output Real score,reach;
  equation
    // A taxiway is a centreline. An apron already describes its full paved extent.
    reach = min(apron,max(0,taxiway-6));
    score = reach+min(0.65*reach,4)+max(0,12-width)*3-0.03*min(80,width);
  end Access;

  model Survey "Explicit aeroway tags outrank names and unlabelled inferred sheds"
    input Real tagged,named "0 unknown, 1 hangar, 2 passenger terminal";
    input Real plain "Unlabelled building with compatible use";
    input Real reach,width,area,coverage;
    output Real program "Parcel use, 0 ordinary, 4 hangar, 5 passenger terminal";
  equation
    program = noEvent(if tagged>0 then 3+tagged else if named>0 and reach<60 then 3+named
      else if plain>0 and reach<5 and width>=12 and area>=220 and coverage>=0.82 then 4 else 0);
  end Survey;

  model Shell "Clear span, headroom, roof pitch and industrial finishes"
    input Real terminal,span,estimate,variant,red,green,blue;
    output Real height,rise,wallR,wallG,wallB,trimR,trimG,trimB,roofR,roofG,roofB;
  protected
    Real eave,tone,cool;
  equation
    eave = min(14,2.45+0.15*span);
    rise = noEvent(if terminal>0 then 0 else min(2.4,0.058*span));
    height = noEvent(if terminal>0 then min(13,max(7.8,estimate))
      else max(eave+rise,min(estimate,1.24*eave+rise)));
    tone = 0.54+0.17*variant;
    wallR = noEvent(if terminal>0 then 0.48 else tone);
    wallG = noEvent(if terminal>0 then 0.38 else tone*0.98);
    wallB = noEvent(if terminal>0 then 0.27 else tone*0.91);
    cool = noEvent(if variant>0.33 then 1 else 0);
    trimR = 0.26-0.22*cool;
    trimG = 0.065+0.07*cool;
    trimB = 0.032+0.20*cool;
    roofR = 0.44+0.43*red;
    roofG = 0.45+0.43*green;
    roofB = 0.47+0.43*blue;
  end Shell;

  model Elevation "Aircraft bays, folding doors and passenger concourse"
    input Real terminal,width,height,span,front;
    output Real bays,clearWidth,clearHeight,leaves,rear,lights,bands,canopy,reach,columns;
  protected
    Real pitch;
  equation
    rear = noEvent(if width>=2.35*span and span<22 then 1 else 0);
    bays = noEvent(if terminal>0 or width<8 or (front<0.5 and rear<0.5) then 0
      else max(1,min(32,floor(width/max(13,1.2*span)+0.5))));
    pitch = width/max(1,bays);
    clearWidth = max(0,pitch-min(2.3,0.095*pitch));
    clearHeight = min(0.85*height,height-0.55);
    leaves = noEvent(2*max(2,min(12,floor(clearWidth/5.5))));
    lights = noEvent(max(1,min(64,floor(width/3.4))));
    bands = noEvent(max(1,min(4,floor(height/3.9))));
    canopy = min(0.44*width,11);
    reach = min(3.5,0.12*width);
    columns = noEvent(max(1,floor(2*canopy/5.5)));
  end Elevation;

  model Section "One open aircraft door on the apron side, other bays closed with clear glazing"
    input Real width,height,span,front;
    output Real count,opening,clear,head,sill,lintel,paneWidth,gauge,lift;
  protected
    Elevation layout(terminal=0,width=width,height=height,span=span,front=front);
  equation
    count = noEvent(if layout.bays>0 then layout.bays else layout.lights);
    opening = noEvent(if front>0 and layout.bays>0 then floor((layout.bays+1)/2) else 0);
    clear = layout.clearWidth;
    head = layout.clearHeight;
    sill = noEvent(if layout.bays>0 then 0.60*head else 0.65*height);
    lintel = noEvent(if layout.bays>0 then 0.76*head else 0.82*height);
    paneWidth = noEvent(if layout.bays>0 then clear*0.86 else if width<1.2 then 0 else width/count*0.78);
    gauge = min(0.16,width*0.06);
    lift = 0.095;
  end Section;

  model Structure "Clear aircraft floor, steel rafters and high bay lights"
    input Real depth,span,clearance;
    output Real rows,spacing,drop,gauge,slab,radius,power;
  equation
    rows = noEvent(min(32,max(1,ceil(depth/7.5))));
    spacing = depth/rows;
    drop = min(0.32,clearance*0.05);
    gauge = 0.14;
    slab = 0.24;
    radius = min(30,max(8,clearance*1.9));
    power = min(1250,max(150,clearance*span*1.8));
  end Structure;
  annotation(Documentation(info="<html>
<p><code>Access</code> expects wall width and distances to pavement in metres. In
<code>Survey</code> an explicit building tag takes precedence over a name match, which helps
distinguish a passenger terminal from a storage building.</p>
</html>"));
end Hangar;
