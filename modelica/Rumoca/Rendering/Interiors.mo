// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Interiors "Synthetic ground-floor layouts in an OpenHouse footprint"
  model Training "Sample furnished floor plans with and without a private rear room"
    input Real sampleIndex;
    output Real samples,span,run,target,rate;
  protected
    Real s,t;
  equation
    samples = 3600;
    s = 0.61803398875*sampleIndex;
    t = 0.41421356237*sampleIndex;
    span = 0.4 + 6.2*(s-noEvent(floor(s)));
    run = 6.6 + 9.5*(t-noEvent(floor(t)));
    // A partition needs room for a bed and circulation on both sides.
    target = noEvent(if span >= 2.6 and run >= 8.25 and span*run >= 25.5 then 1 else 0);
    rate = 0.19/(1 + 2*sampleIndex/samples);
  end Training;

  model Network "Two tanh neurons and a logistic readout trained by cross entropy"
    input Real span,run,target,rate;
    input Real a,b,c,d,e,f,g,h,k "Residual weights relative to an identity input layer";
    output Real probability,nextA,nextB,nextC,nextD,nextE,nextF,nextG,nextH,nextK;
  protected
    Real x,y,u,v,step,deltaU,deltaV;
  equation
    x = (span-2.6)/1.5;
    y = (run-8.25)/2.5;
    u = tanh((1+a)*x+b*y+c);
    v = tanh(d*x+(1+e)*y+f);
    probability = 1/(1+exp(-g*u-h*v-k));
    step = rate*(target-probability);
    deltaU = step*g*(1-u*u);
    deltaV = step*h*(1-v*v);
    nextA = a+deltaU*x;
    nextB = b+deltaU*y;
    nextC = c+deltaU;
    nextD = d+deltaV*x;
    nextE = e+deltaV*y;
    nextF = f+deltaV;
    nextG = g+step*u;
    nextH = h+step*v;
    nextK = k+step;
  end Network;

  model Staircase "Clear stairwell with a rear landing and closed oak treads"
    input Real width,depth,wall,upper,clearHeight,index;
    output Real count,x,y,z,w,d,h,material;
  protected
    Real edge,foot,landing,pitch,tread,rise,length,top;
  equation
    // Three panels around the opening, upstairs ceiling, side wall, newels,
    // guard rail and eighteen treads. The last step meets the rear landing.
    count=35;
    edge=wall+1.46;
    foot=wall+1.75;
    landing=foot+min(4.77,depth-wall-1.39-foot);
    length=landing-foot;
    pitch=length/18;
    tread=index-17;
    rise=tread*upper/18;
    top=upper+clearHeight;
    x=noEvent(if index<1.5 then (width-wall+edge)/2
      elseif abs(index-4)<0.5 then width/2
      elseif index>4.5 and index<17.5 and abs(index-7)>0.5 then edge-0.06
      else (edge+wall-0.12)/2);
    w=noEvent(if index<1.5 then width-wall-edge elseif abs(index-4)<0.5 then width-2*wall
      elseif index<3.5 then edge-wall elseif abs(index-5)<0.5 then 0.12
      elseif abs(index-7)<0.5 or index>17.5 then edge-wall-0.12 else 0.072);
    y=noEvent(if abs(index-2)<0.5 then (wall+foot)/2 elseif abs(index-3)<0.5 then (depth-wall+landing)/2
      elseif index<4.5 then depth/2 elseif index<6.5 then (landing+foot)/2 elseif index<7.5 then foot
      elseif index<17.5 then foot+(index-8)*length/9 else foot+(tread-0.5)*pitch);
    d=noEvent(if abs(index-2)<0.5 then foot-wall elseif abs(index-3)<0.5 then depth-wall-landing
      elseif index<4.5 then depth-2*wall elseif index<6.5 then length
      elseif index<17.5 then 0.074 else pitch);
    z=noEvent(if index<3.5 then upper-0.08 elseif index<4.5 then top+0.05
      elseif index<5.5 then upper/2 elseif index<7.5 then upper+0.96
      elseif index<17.5 then upper+0.46 else rise/2);
    h=noEvent(if index<3.5 then 0.16 elseif index<4.5 then 0.10 elseif index<5.5 then upper
      elseif index<7.5 then 0.08 elseif index<17.5 then 0.92 else rise);
    material=noEvent(if index<3.5 then 12 elseif index<5.5 then 1 elseif index<17.5 then 2 else 3);
  end Staircase;

  model Decor "Related fabric colours and distinct prints in each home"
    input Real east,north,x,y,z,door,material,w;
    output Real finish,offset,radius,power,red,green,blue;
  protected
    Real key,side,theme,picture,textile,lit,bedside,printIndex,fabricIndex;
  equation
    key=0.5+0.49*sin(4.71*east+5.139*north);
    theme=noEvent(floor(3*key));
    side=noEvent(if x>door then 2 elseif x<2 then 0 else 1);
    printIndex=theme+side+noEvent(floor(z/2.55));
    fabricIndex=theme+noEvent(if abs(x-door)<0.1 then 0 elseif x<door then 1 else 2)+noEvent(floor(z/2.55));
    picture=printIndex-3*noEvent(floor(printIndex/3));
    textile=fabricIndex-3*noEvent(floor(fabricIndex/3));
    finish=noEvent(if abs(material-13)<0.5 then (if textile<0.5 then 13 else 17+textile)
      elseif abs(material-14)<0.5 then (if picture<0.5 then 14 else 19+picture)
      elseif abs(material-4)<0.5 and key<0.34 then 22
      elseif abs(material-4)<0.5 and key>0.68 then 9 else material);
    lit=noEvent(if abs(material-10)<0.5 then 1 else 0);
    bedside=noEvent(if w<0.32 then 1 else 0);
    offset=-0.10+0.11*bedside;
    radius=6.4-3.2*bedside;
    power=lit*(18-13*bedside)*(1+0.12*cos(17*x+11*y));
    red=1;
    green=0.70+0.19*key-0.11*bedside;
    blue=0.41+0.32*key-0.17*bedside;
  end Decor;

  model Bay "Keep a full-width aisle between the aligned front and rear doors"
    input Real width,depth,wall,door,opening,side,storeys,level;
    output Real span,run,origin;
  equation
    origin = noEvent(if side > 0 then wall+(if storeys>1.5 then 1.46 else 0) else width-wall);
    span = side*(door-origin) - opening/2 - 0.16;
    run = depth-2*wall-noEvent(if side>0 and level>0.5 then 1.36 else 0);
  end Bay;

  model Place "Fit an assembly as a unit, leaving the first 1.65 m inside the window clear"
    input Real span,run,height,side,probability,level,kind,dx,dy,z,w,d,h;
    output Real enabled,across,inward,up,sizeX,sizeY,sizeZ;
  protected
    Real split,front,back,center,bay,partition,wing,lamp;
  equation
    split = noEvent(if probability >= 0.55 and span >= 2.45 and run >= 7.85 then 1 else 0);
    front = noEvent(if split > 0 then max(4.50,0.53*run) else run);
    center = max(2.86,0.56*front);
    back = (run+front)/2;
    bay = min(2.10,0.48*span);
    partition = noEvent(if abs(kind-8) < 0.5 then 1 else 0);
    wing = noEvent(if abs(kind-9) < 0.5 then 1 else 0);
    lamp = noEvent(if kind >= 10 and kind < 11.5 then 1 else 0);
    enabled = noEvent(if level>0.5 and kind<6.5 then
      (if abs(kind-5)<0.5 and (side<0 or split>0) and span>=2.22 then 1
       elseif abs(kind-6)<0.5 and side>0 and span>=1.57 then 1 else 0)
      elseif kind < 1.5 then (if side > 0 and span >= 1.05 then 1 else 0)
      elseif kind < 2.5 then (if side > 0 and span >= 2.26 then 1 else 0)
      elseif kind < 3.5 then (if side < 0 and span >= 0.78 then 1 else 0)
      elseif kind < 4.5 then (if side < 0 and span >= 3.16 then 1 else 0)
      elseif kind < 5.5 then (if side > 0 then split else 0)
      elseif kind < 6.5 then (if side < 0 then split else 0)
      elseif kind < 7.5 then (if span >= 0.45 and front >= 6.45 then 1 else 0)
      elseif kind < 9.5 then split
      elseif kind < 10.5 then (if span >= 1.05 then 1 else 0)
      elseif kind < 12.5 then split elseif kind < 13.5 then
        (if span >= 3.7 and front >= 4.90 then split else 0) else split);
    across = noEvent(if kind >= 13.5 then span/2 elseif kind >= 11.5 then span/2+dx
      elseif partition > 0 then span/2 elseif wing > 0 then span-0.055
      elseif lamp > 0 then bay else dx);
    inward = noEvent(if kind >= 11.5 then front+dy elseif kind < 4.5 then center+dy elseif kind < 6.5 then (if level>0.5 and (kind>5.5 or split<0.5) then center+dy else back+dy)
      elseif kind < 7.5 then front-0.98+dy elseif partition > 0 then front
      elseif wing > 0 then back+0.98 elseif kind < 10.5 then center else back);
    up = noEvent(if partition+wing > 0 then height/2 elseif lamp > 0 then height-z else z);
    sizeX = noEvent(if partition > 0 or kind >= 13.5 then span else w);
    sizeY = noEvent(if wing > 0 then run-front-1.96 else d);
    sizeZ = noEvent(if partition+wing > 0 then height else h);
  end Place;

  model Trim "Architectural finish strips in the exact shell frame"
    input Real width,depth,height,wall,door,opening,lintel,window,glass,head,sill;
    input Real side,front,index;
    output Real count,material,x,y,z,w,d,h;
  protected
    Real edge,jamb,face,top,shade,fold,tail,curtainWidth,span;
  equation
    count=22;
    edge=noEvent(if side>0 then width-wall else wall);
    jamb=door+side*opening/2;
    face=noEvent(if front>0 then wall else depth-wall);
    span=abs(jamb-edge);
    top=head+sill;
    shade=window+side*glass/2;
    fold=index-14;
    tail=noEvent(if side>0 then door-opening/2-shade else shade-wall);
    curtainWidth=min(0.37,0.87*tail);
    material=noEvent(if (side<0 and ((index>3.5 and index<5.5) or (index>10.5 and index<13.5)
      or index>21.5)) or (front<0 and (abs(index-6)<0.5 or abs(index-8)<0.5)) then 0
      elseif index<6.5 then 11 elseif index<7.5 then 17 elseif index<9.5 then 11
      elseif front<0 then 0 elseif index<12.5 then 11 elseif index<13.5 then 2
      elseif index<21.5 then (if abs(sin(1.57*fold))>0.5 then 4 else 9) else 13);
    x=noEvent(if index<2.5 then (jamb+edge)/2 elseif index<3.5 then jamb+side*0.054
      elseif index<4.5 then door elseif index<5.5 then width/2
      elseif index<6.5 then edge-side*0.019 elseif index<7.5 then (jamb+edge)/2
      elseif index<8.5 then edge-side*0.042 elseif index<9.5 then (jamb+edge)/2
      elseif index<10.5 then shade+side*0.044 elseif index<13.5 then window
      elseif index<21.5 then shade+side*(fold+0.5)*curtainWidth/8 else door);
    y=noEvent(if index<4.5 then face+front*0.029 elseif index<5.5 then face+front*0.041
      elseif index<6.5 then depth/2 elseif index<7.5 then face+front*0.006
      elseif index<8.5 then depth/2 elseif index<9.5 then face+front*0.027
      elseif index<11.5 then face+0.041 elseif index<12.5 then face+0.084
      elseif index<13.5 then face+0.14 elseif index<21.5 then face+0.14+0.018*cos(3.14*fold)
      else wall+1.65);
    z=noEvent(if index<1.5 then 0.075 elseif index<2.5 then 0.163
      elseif index<3.5 then lintel/2 elseif index<4.5 then lintel+0.057
      elseif index<5.5 then height-0.056 elseif index<6.5 then 0.083
      elseif index<7.5 then 0.33 elseif index<8.5 then height-0.054
      elseif index<9.5 then 0.667 elseif index<10.5 then sill+head/2
      elseif index<11.5 then top+0.046 elseif index<12.5 then sill-0.036
      elseif index<13.5 then top+0.118 elseif index<21.5 then (top+0.22)/2 else 0.011);
    w=noEvent(if index<2.5 then span elseif index<3.5 then 0.108
      elseif index<4.5 then opening+0.28 elseif index<5.5 then width-2*wall
      elseif index<6.5 then 0.038 elseif index<7.5 then span
      elseif index<8.5 then 0.084 elseif index<9.5 then span
      elseif index<10.5 then 0.088 elseif index<11.5 then glass+0.23
      elseif index<12.5 then glass+0.18 elseif index<13.5 then glass+0.19
      elseif index<21.5 then curtainWidth/8 else 0.67*opening);
    d=noEvent(if index<1.5 then 0.036 elseif index<2.5 then 0.048
      elseif index<4.5 then 0.058 elseif index<5.5 then 0.082
      elseif index<6.5 then depth-2*wall elseif index<7.5 then 0.012
      elseif index<8.5 then depth-2*wall elseif index<9.5 then 0.054
      elseif index<11.5 then 0.082 elseif index<12.5 then 0.168
      elseif index<13.5 then 0.04 elseif index<21.5 then 0.056 else 2.8);
    h=noEvent(if index<1.5 then 0.15 elseif index<2.5 then 0.026 elseif index<3.5 then lintel
      elseif index<4.5 then 0.114 elseif index<5.5 then 0.112 elseif index<6.5 then 0.166
      elseif index<7.5 then 0.66 elseif index<8.5 then 0.108 elseif index<9.5 then 0.042
      elseif index<10.5 then head elseif index<11.5 then 0.092 elseif index<12.5 then 0.072
      elseif index<13.5 then 0.045 elseif index<21.5 then top-0.02 else 0.012);
  end Trim;

  model Floor "Tiled oak pattern at room scale"
    input Real width,depth,wall,i,j;
    output Real cols,rows,x,y,z,w,d,h,material;
  equation
    cols=noEvent(ceil((width-2*wall)/4.2));
    rows=noEvent(ceil((depth-2*wall)/5.5));
    w=(width-2*wall)/cols;
    d=(depth-2*wall)/rows;
    x=wall+(i+0.5)*w;
    y=wall+(j+0.5)*d;
    z=0.002;
    h=0.005;
    material=12;
  end Floor;

  model Catalog "Local metres in a side bay and linear-light PBR factors"
    // Kind, material, centre (across, inward, above floor), dimensions.
    parameter Real parts[:,8] = [
      // Lounge sofa, divided cushions and framed landscape
      1,2,0.49,0,0.19,0.86,2.16,0.22;
      1,4,0.16,0,0.58,0.22,2.16,0.69;
      1,4,0.54,-0.46,0.39,0.75,0.90,0.20;
      1,4,0.54, 0.46,0.39,0.75,0.90,0.20;
      1,4,0.51,-1.00,0.49,0.86,0.16,0.42;
      1,4,0.51, 1.00,0.49,0.86,0.16,0.42;
      1,5,0.36,-0.62,0.675,0.17,0.39,0.37;
      1,6,0.36, 0.64,0.665,0.17,0.36,0.35;
      1,2,0.027,0,1.64,0.05,1.37,0.86;
      1,6,0.056,0,1.64,0.013,1.30,0.79;
      1,14,0.066,0,1.65,0.010,1.10,0.56;
      // Coffee table and a bound book on a woven rug
      2,13,1.31,0,0.009,1.64,2.34,0.016;
      2,6,1.31,-1.06,0.018,1.64,0.04,0.004;
      2,6,1.31, 1.06,0.018,1.64,0.04,0.004;
      2,2,1.62,-0.44,0.19,0.51,0.06,0.36;
      2,2,1.62, 0.44,0.19,0.51,0.06,0.36;
      2,3,1.62,0,0.40,0.65,1.15,0.07;
      2,5,1.66,0.18,0.455,0.26,0.34,0.04;
      // Galley, island sink, hob, oven and wall cupboards
      3,2,0.32,0,0.08,0.54,2.68,0.16;
      3,3,0.31,0,0.49,0.60,2.68,0.70;
      3,11,0.34,0,0.875,0.66,2.73,0.07;
      3,15,0.016,0,1.195,0.029,2.69,0.572;
      3,7,0.34,-0.57,0.92,0.42,0.60,0.03;
      3,8,0.12,-0.57,1.03,0.04,0.04,0.24;
      3,8,0.20,-0.57,1.14,0.19,0.04,0.035;
      3,7,0.34,0.65,0.92,0.48,0.62,0.03;
      3,8,0.22,0.49,0.94,0.16,0.16,0.015;
      3,8,0.22,0.80,0.94,0.16,0.16,0.015;
      3,8,0.46,0.49,0.94,0.16,0.16,0.015;
      3,8,0.46,0.80,0.94,0.16,0.16,0.015;
      3,7,0.672,0.48,0.796,0.03,0.058,0.058;
      3,7,0.672,0.65,0.796,0.03,0.058,0.058;
      3,7,0.672,0.82,0.796,0.03,0.058,0.058;
      3,8,0.64,-0.90,0.74,0.064,0.22,0.034;
      3,8,0.64,-0.02,0.74,0.064,0.22,0.034;
      3,11,0.355,0,1.83,0.019,0.74,0.55;
      3,11,0.355,0.89,1.83,0.019,0.74,0.55;
      3,11,0.355,-0.89,1.83,0.019,0.74,0.55;
      3,8,0.62,0.65,0.51,0.075,0.64,0.64;
      3,7,0.66,0.65,0.48,0.02,0.53,0.39;
      3,8,0.69,0.65,0.75,0.065,0.48,0.045;
      3,2,0.62,-0.40,0.49,0.02,0.016,0.69;
      3,3,0.18,-0.89,1.83,0.34,0.86,0.69;
      3,3,0.18,0,1.83,0.34,0.86,0.69;
      3,3,0.18,0.89,1.83,0.34,0.86,0.69;
      3,8,0.37,0,1.58,0.04,0.26,0.03;
      3,8,0.37,0.89,1.58,0.04,0.26,0.03;
      3,8,0.37,-0.89,1.58,0.04,0.26,0.03;
      // Dining pedestal, chairs and runner
      4,13,2.13,0,0.011,1.98,2.23,0.013;
      4,2,2.13,0,0.36,0.30,0.39,0.72;
      4,3,2.13,0,0.755,0.92,1.30,0.07;
      4,5,2.13,0,0.80,0.26,1.31,0.02;
      4,11,1.83,0,0.80,0.25,0.25,0.02;
      4,11,2.43,0,0.80,0.25,0.25,0.02;
      4,6,2.13,-0.27,0.92,0.15,0.15,0.22;
      4,16,2.13,-0.27,1.12,0.04,0.04,0.22;
      4,16,2.02,-0.27,1.12,0.20,0.08,0.055;
      4,16,2.23,-0.27,1.19,0.17,0.07,0.055;
      4,2,1.27,-0.16,0.24,0.045,0.045,0.46;
      4,2,1.27,0.16,0.24,0.045,0.045,0.46;
      4,2,1.57,-0.16,0.24,0.045,0.045,0.46;
      4,2,1.57,0.16,0.24,0.045,0.045,0.46;
      4,4,1.42,0,0.47,0.41,0.44,0.08;
      4,2,1.23,0,0.70,0.06,0.44,0.47;
      4,2,2.69,-0.16,0.24,0.045,0.045,0.46;
      4,2,2.69,0.16,0.24,0.045,0.045,0.46;
      4,2,2.99,-0.16,0.24,0.045,0.045,0.46;
      4,2,2.99,0.16,0.24,0.045,0.045,0.46;
      4,4,2.84,0,0.47,0.41,0.44,0.08;
      4,2,3.03,0,0.70,0.06,0.44,0.47;
      // Bed, headboard, blanket, pillows and bedside lamp
      5,2,1.08,0,0.17,2.10,1.62,0.29;
      5,3,0.09,0,0.55,0.12,1.73,1.09;
      5,6,1.14,0,0.44,1.99,1.59,0.26;
      5,4,1.45,0,0.59,1.40,1.65,0.10;
      5,5,1.81,0,0.65,0.36,1.65,0.04;
      5,6,0.43,-0.39,0.64,0.43,0.66,0.16;
      5,6,0.43, 0.39,0.64,0.43,0.66,0.16;
      5,3,0.30,-1.18,0.29,0.49,0.46,0.58;
      5,8,0.31,-1.18,0.75,0.05,0.05,0.34;
      5,10,0.31,-1.18,0.97,0.27,0.27,0.25;
      // Work desk, display, keyboard and task chair
      6,2,0.37,-0.66,0.36,0.65,0.06,0.72;
      6,2,0.37, 0.66,0.36,0.65,0.06,0.72;
      6,3,0.38,0,0.75,0.73,1.46,0.06;
      6,7,0.23,0,0.99,0.06,0.08,0.43;
      6,7,0.28,0,1.16,0.07,0.75,0.46;
      6,4,0.32,0,1.16,0.012,0.70,0.41;
      6,7,0.58,0,0.80,0.16,0.44,0.04;
      6,8,1.11,0,0.24,0.14,0.14,0.48;
      6,7,1.11,0,0.05,0.48,0.48,0.10;
      6,9,1.11,0,0.49,0.44,0.44,0.10;
      6,9,1.32,0,0.75,0.09,0.44,0.49;
      // Bookshelf, paperbacks, private room wall and ceiling fixtures
      7,2,0.06,0,0.86,0.08,1.17,1.72;
      7,3,0.21,-0.56,0.86,0.29,0.05,1.72;
      7,3,0.21,0.56,0.86,0.29,0.05,1.72;
      7,3,0.21,0,1.69,0.30,1.09,0.06;
      7,3,0.21,0,1.20,0.30,1.09,0.06;
      7,3,0.21,0,0.74,0.30,1.09,0.06;
      7,3,0.21,0,0.29,0.30,1.09,0.06;
      7,4,0.24,0.31,1.38,0.21,0.38,0.30;
      7,5,0.24,0.05,1.41,0.21,0.12,0.36;
      7,6,0.24,-0.30,0.93,0.21,0.38,0.32;
      7,9,0.24,-0.02,0.91,0.21,0.15,0.28;
      7,5,0.24,0.15,0.48,0.21,0.49,0.32;
      8,1,0,0,0,1,0.12,1;
      9,1,0,0,0,0.11,1,1;
      10,8,0,0,0.035,0.54,0.54,0.07;
      10,10,0,0,0.080,0.45,0.45,0.04;
      11,8,0,0,0.035,0.54,0.54,0.07;
      11,10,0,0,0.080,0.45,0.45,0.04;
      // Framed print over a console and a plant at the room divider
      12,2,0,-0.091,1.62,1.57,0.062,1.04;
      12,11,0,-0.129,1.62,1.49,0.022,0.96;
      12,14,0,-0.145,1.62,1.34,0.012,0.81;
      13,2,-0.71,-0.28,0.41,0.082,0.39,0.82;
      13,2, 0.71,-0.28,0.41,0.082,0.39,0.82;
      13,3,0,-0.28,0.82,1.65,0.42,0.07;
      13,3,0,-0.28,0.17,1.35,0.34,0.05;
      13,6,0.53,-0.26,0.975,0.22,0.22,0.24;
      13,16,0.53,-0.26,1.19,0.18,0.20,0.23;
      13,16,0.40,-0.29,1.16,0.21,0.12,0.13;
      13,16,0.62,-0.26,1.33,0.11,0.14,0.19;
      13,9,-0.36,-0.26,0.89,0.31,0.23,0.07;
      13,5,-0.32,-0.27,0.96,0.33,0.22,0.07;
      14,11,0,-0.078,0.082,1,0.035,0.164;
      14,11,0,-0.078,0.787,1,0.035,0.057;
      14,17,0,-0.064,0.406,1,0.008,0.80];
    // Red, green, blue, roughness, metalness, texture (1 oak, 2 weave), emission.
    parameter Real finishes[:,7] = [
      0.72,0.69,0.62,0.83,0,0,0;
      0.19,0.085,0.035,0.56,0,1,0;
      0.53,0.29,0.12,0.47,0,1,0;
      0.075,0.31,0.32,0.89,0,2,0;
      0.86,0.35,0.082,0.90,0,2,0;
      0.93,0.88,0.74,0.83,0,2,0;
      0.028,0.032,0.041,0.29,0.25,0,0;
      0.56,0.55,0.52,0.30,0.90,0,0;
      0.19,0.24,0.32,0.94,0,2,0;
      1.00,0.91,0.71,0.48,0,0,0.68;
      0.96,0.93,0.85,0.53,0,0,0.13;
      0.62,0.40,0.23,0.54,0,3,0;
      0.92,0.88,0.82,0.95,0,4,0;
      1.00,1.00,1.00,0.79,0,5,0;
      0.64,0.87,0.85,0.32,0,6,0.06;
      0.10,0.37,0.092,0.71,0,0,0;
      0.23,0.39,0.38,0.73,0,0,0.04;
      0.89,0.90,0.94,0.96,0,7,0;
      0.97,0.93,0.88,0.96,0,8,0;
      1,1,1,0.78,0,9,0;
      1,1,1,0.78,0,10,0;
      0.46,0.17,0.11,0.88,0,2,0];
    output Real count,materials;
  equation
    count = size(parts,1);
    materials = size(finishes,1);
  end Catalog;

  model Texture "Periodic fine-grained oak and woven cloth"
    input Real u,v,grain;
    output Real red,green,blue,nx,ny,nz,roughness;
  protected
    Real x,y,phase,lobe,slopeU,slopeV,scale;
    Real plank,along,vertical,horizontal,joint,albedo,board,finish,oak,border,pattern;
    Real rug,tile,seam,art,sky,mesa,sunset,ridge;
    Real motif,arc,horizon;
  equation
    x = 6.283185307179586*u;
    y = 6.283185307179586*v;
    phase = 12*y+2*sin(x+sin(2*y))+0.4*sin(3*x+2*y);
    lobe = noEvent(if grain < 1.5 then 0.6*sin(phase)+0.4*sin(2*phase)
      else 0.5*sin(23*x)+0.5*sin(23*y));
    plank=noEvent(floor(18*v));
    along=3*u+0.43*plank;
    horizontal=along-noEvent(floor(along));
    vertical=18*v-plank;
    joint=min(5*min(horizontal,1-horizontal),min(vertical,1-vertical));
    board=sin(6.83*plank+34.2*noEvent(floor(along)));
    finish=sin(26*vertical+3.8*sin(x+board)+board);
    oak=0.90+0.071*board+0.028*finish+0.017*sin(56*vertical+4*finish)-0.29*max(0,1-15*joint);
    border=min(min(u,1-u),min(v,1-v));
    pattern=cos(6*x)*cos(9*y);
    rug=noEvent(if border<0.022 or abs(border-0.066)<0.009 then 1 elseif border<0.09 then 0
      elseif abs(cos(3*x))+abs(cos(5*y))<0.52 or pattern>0.7 then 1 else 2);
    tile=8*u+0.5*noEvent(floor(4*v));
    seam=noEvent(if min(tile-floor(tile),4*v-floor(4*v))<0.052 then 0.56 else 0.98);
    sky=0.52+0.10*cos(1.6*x)+0.046*cos(4*x);
    mesa=0.66+0.09*sin(1.4*x)+0.023*cos(7*x);
    ridge=0.79+0.11*sin(0.6*x+1.4);
    sunset=(u-0.69)^2+0.36*(v-0.28)^2;
    art=noEvent(if v>ridge then 0 elseif v>mesa then 1 elseif v>sky then 2
      elseif sunset<0.007 then 3 else 4);
    arc=(u-0.53)^2+0.56*(v-0.53)^2;
    horizon=v+0.12*cos(2*x)+0.08*sin(3*x);
    motif=noEvent(if grain<7.5 then
        (if border<0.037 or abs(border-0.08)<0.012 then 0
         elseif cos(5*x+2.5*abs(sin(3*y)))>0.36 then 1 else 2)
      elseif grain<8.5 then
        (if border<0.05 or abs(cos(2*x)+cos(3*y))<0.18 then 2
         elseif cos(2*x)+cos(3*y)>0 then 0 else 1)
      elseif grain<9.5 then
        (if abs(arc-0.075)<0.019 or arc<0.013 then 2
         elseif arc<0.16 and u+0.25*v<0.68 then 0 else 1)
      else (if horizon>0.74 then 0 elseif horizon>0.46 then 1
        elseif (u-0.26)^2+0.37*(v-0.31)^2<0.012 then 2 else 3));
    albedo=noEvent(if grain<1.5 then 0.89+0.059*lobe elseif grain<2.5 then 0.90+0.10*lobe
      elseif grain<3.5 then oak elseif grain<5.5 or grain>6.5 then 0.95+0.045*lobe else seam);
    red=albedo*noEvent(if grain>6.5 then (if motif<0.5 then 0.08 elseif motif<1.5 then 0.92 elseif motif<2.5 then 0.76 else 0.72)
      elseif abs(grain-4)<0.5 then (if rug<0.5 then 0.17 elseif rug<1.5 then 0.95 else 0.72)
      elseif abs(grain-5)<0.5 then (if art<0.5 then 0.15 elseif art<1.5 then 0.28 elseif art<2.5 then 0.54 else 1) else 1);
    green=albedo*noEvent(if grain>6.5 then (if motif<0.5 then 0.26 elseif motif<1.5 then 0.81 elseif motif<2.5 then 0.45 else 0.82)
      elseif abs(grain-4)<0.5 then (if rug<0.5 then 0.26 elseif rug<1.5 then 0.84 else 0.33)
      elseif abs(grain-5)<0.5 then (if art<0.5 then 0.25 elseif art<1.5 then 0.46 elseif art<2.5 then 0.66 elseif art<3.5 then 0.67 else 0.89) else 1);
    blue=albedo*noEvent(if grain>6.5 then (if motif<0.5 then 0.32 elseif motif<1.5 then 0.56 elseif motif<2.5 then 0.18 else 0.92)
      elseif abs(grain-4)<0.5 then (if rug<0.5 then 0.35 elseif rug<1.5 then 0.68 else 0.22)
      elseif abs(grain-5)<0.5 then (if art<0.5 then 0.32 elseif art<1.5 then 0.48 elseif art<2.5 then 0.66 elseif art<3.5 then 0.24 else 0.69) else 1);
    roughness = 0.93-0.07*lobe;
    slopeU = noEvent(if grain<1.5 then -0.014*cos(phase) elseif abs(grain-3)<0.5 then 0.01*finish else -0.095*cos(23*x));
    slopeV = noEvent(if grain<1.5 then -0.065*cos(phase) elseif abs(grain-3)<0.5 then 0.025*finish+0.25*(2*vertical-1)*max(0,1-12*joint) else 0.095*cos(23*y));
    scale = 1/sqrt(1+slopeU*slopeU+slopeV*slopeV);
    nx = 0.5+0.5*slopeU*scale;
    ny = 0.5+0.5*slopeV*scale;
    nz = 0.5+0.5*scale;
  end Texture;

  annotation(Documentation(info="<html><p>Measured footprints constrain generated layouts. An independently trained two-neuron classifier chooses whether each side bay can host an additional room. The furnishings and room labels are procedural and do not describe the surveyed occupants or their possessions.</p></html>"));
end Interiors;
