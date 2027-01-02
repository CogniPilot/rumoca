within RumPakStd.Entities.Hobie16;
package Rigging "Constrained sail edges and fittings for both sailing plants"
  model BattenCaps "Moulded fittings in the moving leech frame, dimensions in metres"
    parameter Real stripWidth[2]={.022,.014},stripHeight=.018,stripThickness=.0025,stripOffset=.003;
    parameter Real depth[2]={.005,.004},bevel=.0005,holeRadius=.0022;
    parameter Real mainHoles[2,2]={{-.005,.029},{.005,.029}},jibHoles[1,2]={{.0038,.029}};
    parameter Real main[10,5]={
      {0,-.0125,.010,0,0},{2,-.0125,.024,-.0105,.035},{2,-.009,.040,-.003,.040},
      {2,-.0015,.040,-.0015,.038},{1,-.0015,.033,0,0},{2,0,.030,.0015,.033},
      {1,.0015,.038,0,0},{2,.0015,.040,.003,.040},{2,.009,.040,.0105,.035},
      {2,.0125,.024,.0125,.010}};
    parameter Real jib[14,5]={
      {0,-.007,.011,0,0},{2,-.0085,.012,-.0085,.018},{1,-.0085,.036,0,0},
      {2,-.0085,.039,-.006,.039},{2,-.004,.039,-.004,.0365},{1,-.004,.024,0,0},
      {2,-.004,.021,-.0025,.021},{2,-.001,.021,-.001,.024},{1,-.001,.0355,0,0},
      {2,-.001,.038,.002,.038},{1,.006,.038,0,0},{2,.0085,.038,.0085,.0355},
      {1,.0085,.018,0,0},{2,.0085,.012,.007,.011}};
    annotation(Documentation(info="<html><p>The mainsail and jib caps share their attachment frame with the batten strip. Paired dimensions list the mainsail first.</p><p>Each outline starts at a point (0), then follows straight segments (1) or quadratic Bézier segments (2). A quadratic row gives the control point followed by the endpoint. Hole centres use the same coordinates.</p></html>"));
  end BattenCaps;

  partial model Display "Compact geometry in hull axes, evaluated at the same instant as the links"
    output Real spine[13,3] "Step, ten luff stations, masthead and forward direction";
    output Real mainCloth[40,3] "Mainsail seated in the rotating mast and boom tracks";
    output Real jibPanels[24,3] "Jib with the loaded wire sewn into its leading edge";
    output Real jibCloth[25,3] "Jib surface with cut clew in glTF vertex order";
    output Real wires[3,3,3] "Port and starboard shrouds and the separate slack forestay";
    output Real luffWire[1,6,3] "Load-bearing jib stay between the tack pin and the halyard";
    output Real hardware[10,3,3] "Origins and local X and Y directions of the moving metalwork";
    output Real running[6,2,3] "Take-up cord, head halyard, downhaul and outhaul";
    output Real streamers[2,5,3] "Red port and green starboard bridle telltales";
  equation
    jibCloth=Rig.cutClew(jibPanels);
    for i in 1:6 loop
      luffWire[1,i,:]=jibPanels[4*i-3,:];
    end for;
  end Display;

  function standing "Keep all four wires on the same tang and on the actual deck pins"
    input Real paths[4,3,3];
    output Real stays[3,3,3];
  protected
    Real tang[3],pin[3],delta[3];
    Integer line;
  algorithm
    tang:=paths[3,3,:];
    for i in 1:3 loop
      line:=if i==3 then 4 else i;
      // The second adjuster is a rigid 200 mm strap. A sampled prediction
      // can drift in length, so retain its direction and enforce the pin span.
      pin:=if i==3 then paths[3,1,:]+.20*Rig.unit(paths[4,1,:]-paths[3,1,:],{0,0,1})
        else {-.30,(3-2*i)*1.15,.329};
      delta:=paths[line,2,:]-.5*(paths[line,1,:]+paths[line,3,:]);
      stays[i,1,:]:=pin;
      stays[i,2,:]:=.5*(pin+tang)+delta;
      stays[i,3,:]:=tang;
    end for;
  end standing;

  function loft "Use the same stations for the spar rings, cloth edges and rigging"
    input Real panels[64,3],stations[8,3],luff[3,3],hinge[3],boom[3,3],clewOffset,turn;
    output Real main[40,3],jib[24,3],axis[13,3];
  protected
    constant Real seams[10]={0,.09,.20,.30,.40,.50,.61,.72,.86,1};
    constant Real jibSeams[6]={0,.12,.33,.51,.70,1};
    constant Real rake=.112;
    Real forward[3],drop[3],fraction,t,correction[3],reach;
    Integer lower;
  algorithm
    main:=Rig.sailFoot(panels[1:40,:],hinge,boom,clewOffset);
    jib:=panels[41:64,:];
    axis:=zeros(13,3);
    forward:={sin(rake)^2+cos(rake)^2*cos(turn),cos(rake)*sin(turn),
      -sin(rake)*cos(rake)*(1-cos(turn))};
    axis[1,:]:=stations[1,:];
    axis[12,:]:=stations[8,:];
    axis[13,:]:=forward;
    // The sliding gooseneck and the bolt rope occupy the same 42 mm offset.
    drop:=hinge+.042*forward-stations[2,:];
    for i in 1:10 loop
      fraction:=seams[i];
      lower:=min(6,2+integer(5*fraction));
      t:=5*fraction-(lower-2);
      axis[1+i,:]:=(1-t)*stations[lower,:]+t*stations[lower+1,:]+(1-fraction)*drop;
    end for;
    // The shroud tang lies between two battens. Its displacement must also
    // constrain the intervening segment when the spar bows under load.
    t:=min(1,max(0,(luff[3,3]-axis[8,3])/max(1e-6,axis[9,3]-axis[8,3])));
    correction:=luff[3,:]-((1-t)*axis[8,:]+t*axis[9,:]);
    axis[8,:]:=axis[8,:]+correction;
    axis[9,:]:=axis[9,:]+correction;
    for i in 1:10 loop
      main[4*i-3,:]:=axis[1+i,:]-.042*forward;
    end for;
    // The exposed upper piece is the halyard. The hoisted jib has a
    // separate luff wire from the longer stay on the pivoting adjuster.
    reach:=4.877/sqrt((5.85-.93)^2+(.44-(5.85-.443)*tan(rake)-2.174)^2);
    for i in 1:6 loop
      fraction:=reach*jibSeams[i];
      lower:=if fraction<.5 then 1 else 2;
      t:=2*fraction-(lower-1);
      jib[4*i-3,:]:=(1-t)*luff[lower,:]+t*luff[lower+1,:];
    end for;
  end loft;

  function fitting "Align a swage or adjuster along local Y with the clevis pin across it"
    input Real base[3],endPoint[3];
    output Real frame[3,3];
  algorithm
    frame[1,:]:=base;
    frame[3,:]:=Rig.unit(endPoint-base,{0,0,1});
    frame[2,:]:=Rig.unit(cross(frame[3,:],{0,1,0}),{1,0,0});
  end fitting;

  function attachments "Pivot the fittings and terminate each rope at its moving eye"
    input Real axis[13,3],stays[3,3,3],main[40,3],jib[24,3],boom[3,3];
    output Real frames[10,3,3],lines[6,2,3];
  protected
    Real transverse[3],base[3],t,y;
  algorithm
    frames:=zeros(10,3,3);
    lines:=zeros(6,2,3);
    transverse:=Rig.unit(cross({0,0,1},axis[13,:]),{0,1,0});
    frames[1,:,:]:=fitting(jib[1,:],stays[3,1,:]);
    frames[2,1,:]:=main[1,:];
    frames[3,1,:]:=axis[1,:]+{0,0,.031};
    t:=min(1,.147/max(.001,axis[2,3]-axis[1,3]));
    base:=(1-t)*axis[1,:]+t*axis[2,:]-.055*axis[13,:];
    frames[4,1,:]:=base;
    for i in 2:4 loop
      frames[i,2,:]:=axis[13,:];
      frames[i,3,:]:=transverse;
    end for;
    for i in 1:3 loop
      frames[3+2*i,:,:]:=fitting(stays[i,1,:],stays[i,2,:]);
      frames[4+2*i,:,:]:=fitting(stays[i,3,:],stays[i,2,:]);
    end for;
    lines[1,1,:]:={2.43,0,.65};
    lines[1,2,:]:=stays[3,1,:];
    lines[2,1,:]:=jib[21,:];
    lines[2,2,:]:=stays[3,3,:];
    for i in 1:3 loop
      y:=(i-2)*.009;
      lines[2+i,1,:]:=base+y*transverse;
      lines[2+i,2,:]:=main[1,:]+boom*{-.055,y,-.03};
    end for;
    lines[6,1,:]:=main[4,:];
    lines[6,2,:]:=main[1,:]-2.873*boom[:,1];
  end attachments;

  function bridleTapes "Short woven ribbons attached at the midpoint of each bridle leg"
    input Real bridles[2,7],direction[2,3],up[3];
    output Real paths[2,5,3];
  protected
    Real origin[3],tail[3],across[3],t;
  algorithm
    for i in 1:2 loop
      origin:=.5*(bridles[i,1:3]+bridles[i,4:6]);
      tail:=Rig.unit(direction[i,:],-up);
      across:=Rig.unit(cross(tail,up),{0,1,0});
      for j in 1:5 loop
        t:=(j-1)/4;
        paths[i,j,:]:=origin+.27*t*tail+.007*t*sin(2*Modelica.Constants.pi*t)*across
          +.009*t*t*sin(2.5*Modelica.Constants.pi*t)*up;
      end for;
    end for;
  end bridleTapes;
  annotation(Documentation(info="<html>
<p>Use <code>loft</code> to align the spar rings and cloth edges at the same stations. The
moving fittings use local Y along the fitting, so apply their orientation before interpreting
rope attachment positions.</p>
</html>"));
end Rigging;
