// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package FloodSurface "Surface motion over the mean fill supplied by a compartment reservoir"
  constant Real gravity=9.80665;

  model Grid "Cell spacing in the flooded well"
    input Real columns,rows,length,width;
    output Real dx,dy,count;
  equation
    dx=length/max(1,columns-1);
    dy=width/max(1,rows-1);
    count=columns*rows;
  end Grid;

  model Forcing "Gravity in forward/port coordinates and inertia in forward/starboard grid axes"
    input Real upX,upY,upZ,speed,shaft,sway,yawRate,dt,lastSurge,lastSway;
    output Real slopeX,slopeY,surge,forward,starboard;
  protected
    Real ax,ay,turn;
  equation
    slopeX=-upX/max(.25,upZ);
    slopeY=-upY/max(.25,upZ);
    turn=if noEvent(shaft>0) then 1 else if noEvent(shaft<0) then -1 else 0;
    surge=sqrt(max(0,speed*speed-sway*sway))*turn;
    ax=(surge-lastSurge)/max(1e-12,dt)-yawRate*sway;
    ay=(sway-lastSway)/max(1e-12,dt)+yawRate*surge;
    forward=if noEvent(dt>0 and dt<.5) then min(9,max(-9,-ax)) else 0;
    starboard=if noEvent(dt>0 and dt<.5) then min(9,max(-9,ay)) else 0;
  end Forcing;

  model Frame "Restart a dry pool or a discontinuous clock with a level surface"
    input Real elapsed,previous,mean;
    output Real reset,dry,clear;
  equation
    reset=if noEvent(elapsed<0 or elapsed>.5 or previous<=0 or mean<=0) then 1 else 0;
    dry=noEvent(if mean<=0 then 1 else 0);
    clear=noEvent(if reset>0 and (dry<1 or previous>0) then 1 else 0);
  end Frame;

  model Cover "Optical coverage of a flooded well"
    input Real mean;
    output Real visible,opacity;
  equation
    visible=if noEvent(mean>.001) then 1 else 0;
    opacity=.29+.36*(1-exp(-mean*6));
  end Cover;

  model Column "Leave some fluid entrained by moving walls as the free surface is reprojected"
    input Real depth,previous,mean,level,prior,reset;
    output Real height,excess,wet;
  protected
    Real retained;
  equation
    retained=if noEvent(mean>=previous) then depth+(mean-previous) else depth*mean/max(1e-12,previous);
    height=if noEvent(reset>.5) then mean+level else retained+.82*(level-prior);
    excess=max(0,height)-mean;
    wet=noEvent(if height>0 then 1 else 0);
  end Column;

  model Drain "When a cell dries out, redistribute its unfulfilled share among remaining donors"
    input Real depth,drop;
    output Real height,excess,remove;
  equation
    height=max(0,depth-drop);
    excess=noEvent(if depth>0 then max(0,drop-depth) else 0);
    remove=noEvent(if depth>0 and depth<=drop then 1 else 0);
  end Drain;

  model Drawdown "Redistribute only the excess volume above the dry floor among wet cells"
    input Real excess,wet;
    output Real drop;
  equation
    drop=if noEvent(excess>1e-11 and wet>0) then excess/max(1,wet) else 0;
  end Drawdown;

  model Step "Bound the gravity wave Courant number independently of the display rate"
    input Real elapsed,dx,dy,highest,previous;
    output Real steps,dt,decay;
  protected
    Real limit;
  equation
    limit=.3*min(dx,dy)/sqrt(gravity*max(.1,highest));
    steps=-noEvent(floor(-elapsed/min(limit,1/90)));
    dt=elapsed/max(1,steps);
    decay=exp(-dt*(.85+.04/max(.01,previous)));
  end Step;

  model Exchange "Upwind flux across one interior face, limited to a quarter of the donor cell"
    input Real a,b,levelA,levelB,velocity,dt,acceleration,spacing,decay;
    output Real speed,flux;
  protected
    Real head,trial,donor;
  equation
    head=(b-levelB)-(a-levelA);
    trial=(velocity+dt*(acceleration-gravity*head/spacing))*decay;
    donor=if noEvent(trial>0) then a else b;
    speed=if noEvent(donor>1e-5) then min(3,max(-3,trial)) else 0;
    flux=donor*min(.25,max(-.25,speed*dt/spacing));
  end Exchange;

  model Datum "Height of a horizontal plane relative to the moving compartment floor"
    input Real x,aft,fore,width,row,rows,slopeX,slopeY;
    output Real level;
  equation
    level=slopeX*(x-(aft+fore)*.5)+slopeY*width*(1-2*row/rows);
  end Datum;

  model Vertex "Follow the flared liner as the water crosses the floor or reaches the roof"
    input Real row,rows,width,meanWidth,base,depth,slopeY,roof,u,v;
    output Real y,z,speed,fill;
  protected
    Real fraction,height;
  equation
    fraction=1-2*row/rows;
    y=fraction*width;
    height=base+depth+slopeY*(y-fraction*meanWidth);
    z=max(base,min(roof,height));
    speed=sqrt(u*u+v*v);
    fill=if noEvent(height>roof or depth<=0) then 0 else max(0,height-base);
  end Vertex;

  model Runnel "Sheet of water spilling over the companionway before the cabin sole floods"
    input Real inflow,level,deckDepth,sole,clock,u,v;
    output Real visible,x,y,z;
  protected
    Real spread,froth,lip;
  equation
    lip=.55+deckDepth;
    visible=if noEvent(inflow>.00005 and level<lip) then 1 else 0;
    spread=min(1,sqrt(max(0,inflow)/.026));
    froth=.006*sin(23*u-15*clock+4*v);
    x=1.16+.32*u;
    y=.454+v*(.03+.115*spread+froth);
    z=max(level,max(sole+.004,lip+(sole-lip)*u))+.01+froth;
  end Runnel;
  annotation(Documentation(info="<html>
<p>A compartment reservoir supplies the mean water level. <code>Grid</code> places samples at
both ends of each span, so five columns across a length of 2 m give a spacing of 0.5 m. Local
waves are measured relative to the mean.</p>
</html>"));
end FloodSurface;
