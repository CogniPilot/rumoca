within Rumoca.Marine.Environment;
model WindProbe "Sample the same wind as the wave grid without storing wave roughness"
  extends WindAdvection;
protected
  discrete Real speed(start=0,fixed=true),direction(start=0,fixed=true),meanShift(start=0,fixed=true);
  discrete Real c(start=1,fixed=true),s(start=0,fixed=true);
  discrete Real cx[8](each start=0,each fixed=true),cy[8](each start=0,each fixed=true);
  discrete Real width[8](each start=1,each fixed=true),lengths[8](each start=1,each fixed=true);
  discrete Real turn[8](each start=0,each fixed=true),gain[8](each start=0,each fixed=true);
  function probe
    input Real east,north,period,speed,direction,c,s,meanShift;
    input Real cx[8],cy[8],width[8],lengths[8],turn[8],gain[8];
    output Real wind[3];
  protected
    Real x,y,row,col,eastOffsets[2,8],northOffsets[2,8],cells[2,2,3];
  algorithm
    x:=mod(east,period)*n/period;
    y:=mod(north,period)*n/period;
    col:=min(n-1,floor(x));
    row:=min(n-1,floor(y));
    for i in 1:2 loop
      for g in 1:8 loop
        eastOffsets[i,g]:=offset(mod(col+i-1,n)*period/n,cx[g],period);
        northOffsets[i,g]:=offset(mod(row+i-1,n)*period/n,cy[g],period);
      end for;
    end for;
    for j in 1:2 loop
      for i in 1:2 loop
        cells[j,i,:]:=gustCell(eastOffsets[i,:],northOffsets[j,:],0,speed,direction,c,s,
          meanShift,width,lengths,turn,gain,0,0,0);
      end for;
    end for;
    // The four neighbours already include the wrap at the tile seam.
    for axis in 1:2 loop
      wind[axis]:=windCellValue(cells[1,1,axis],cells[1,2,axis],
        cells[2,1,axis],cells[2,2,axis],x-col,y-row);
    end for;
    wind[3]:=0;
  end probe;
equation
  when sample(0,dt) then
    (speed,direction,c,s,meanShift,cx,cy,width,lengths,turn,gain)=
      gustPattern(meanEast,meanNorth,gustEast,gustNorth,weatherTime,seed,period);
  end when;
  boatWind=probe(east,north,period,speed,direction,c,s,meanShift,
    cx,cy,width,lengths,turn,gain);
end WindProbe;
