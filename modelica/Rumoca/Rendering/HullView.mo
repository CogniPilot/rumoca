// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package HullView "Section frames and edge offsets for hydrostatic overlays"
  model Grid "Forward neighbours in the surface mesh, including the optional cloth diagonal"
    input Real columns,rows,index,diagonals;
    output Real column,row,across,along,diagonal;
  equation
    row=noEvent(floor(index/max(1,columns)));
    column=index-row*columns;
    across=noEvent(if column+1<columns then index+1 else -1);
    along=noEvent(if row+1<rows then index+columns else -1);
    diagonal=noEvent(if diagonals>0 and across>=0 and along>=0 then along+1 else -1);
  end Grid;

  model Rim "Twelve segments and four axial rails of a housing or duct"
    input Real axis,index,x,y,z,hx,hy,hz;
    output Real segments,rail,ax,ay,az,bx,by,bz;
  protected
    Real theta,c,s;
  equation
    segments=12;
    rail=noEvent(if index-3*floor(index/3)<1 then 1 else 0);
    theta=index*atan2(0,-1)/(segments/2);
    c=cos(theta);
    s=sin(theta);
    ax=x+hx*noEvent(if axis<2 then -1 else c);
    ay=y+hy*noEvent(if axis<2 then c else s);
    az=z+hz*noEvent(if axis<2 then s else -1);
    bx=noEvent(if axis<2 then x+hx else ax);
    by=ay;
    bz=noEvent(if axis<2 then az else z+hz);
  end Rim;

  model Corner "Enumerate each plate edge once from its negative face"
    input Real index,x,y,z,hx,hy,hz;
    output Real vertices,cx,cy,cz,toX,toY,toZ;
  protected
    Real i,j,k;
  equation
    vertices=8;
    k=noEvent(floor(index/4));
    j=noEvent(floor(index/2))-2*k;
    i=index-2*noEvent(floor(index/2));
    cx=x+hx*(2*i-1);
    cy=y+hy*(2*j-1);
    cz=z+hz*(2*k-1);
    toX=noEvent(if i<1 then index+1 else -1);
    toY=noEvent(if j<1 then index+2 else -1);
    toZ=noEvent(if k<1 then index+4 else -1);
  end Corner;

  model Layout "Keep displacements independent on port and starboard hulls"
    input Real separation;
    output Real hulls,levels;
  equation
    hulls=noEvent(if separation>0 then 2 else 1);
    levels=4;
  end Layout;

  model Station "Resolve hull spacing, label anchor and label density"
    input Real separation,side,beam,index,count;
    output Real offset,anchor,label;
  equation
    offset=(1-2*side)*separation;
    anchor=offset+beam;
    label=noEvent(if count<=6 or index-2*floor(index/2)<1 then 1 else 0);
  end Station;

  model Edge "Project a pair of half-breadth fractions about the hull centreline"
    input Real offset,beam,first,last;
    output Real portA,portB,starboardA,starboardB;
  equation
    portA=offset+beam*first;
    portB=offset+beam*last;
    starboardA=offset-beam*first;
    starboardB=offset-beam*last;
  end Edge;
  annotation(Documentation(info="<html>
<p>The surface grid uses zero-based linear indices. At the last column <code>across</code> is
−1, which marks a missing neighbour. Skip that edge to avoid joining one row to the start of
the next.</p>
</html>"));
end HullView;
