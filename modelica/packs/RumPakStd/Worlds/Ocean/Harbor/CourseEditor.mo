// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
model CourseEditor "Commit a chart placement and its anchor depth together between races"
  import Shore=Rumoca.Marine.Sailing.Shore;
  parameter Real editPeriod(unit="s",min=Modelica.Constants.small)=.05;
  parameter Real original[3,3],reach[3],upwind[2],committee[2];
  input Real vessel[2],request,target,east,north;
  input Integer stage;
  discrete output Real stations[3,3](start=original,each fixed=true);
  discrete output Real status(start=0,fixed=true);
protected
  function moveMark
    input Real prior[3,3],index,point[2],anchor[2];
    output Real updated[3,3];
  algorithm
    updated:=prior;
    for i in 1:3 loop
      if abs(index-i)<.5 then
        updated[i,:]:={point[1],point[2],Shore.seabed(anchor[1],anchor[2])};
      end if;
    end for;
  end moveMark;
  function checkPoint
    input Real point[2],anchor[2],prior[3,3],boat[2],gate[2],index;
    input Integer stage;
    output Real status;
  algorithm
    status:=1;
    if stage>=2 and stage<5 then
      status:=5;
    elseif max(abs(point))>250 or index<1 or index>3 or floor(index)<>index then
      status:=4;
    elseif Shore.seabed(point[1],point[2])> -2 or Shore.seabed(anchor[1],anchor[2])> -2 then
      status:=2;
    elseif (point-boat)*(point-boat)<100 or (point-gate)*(point-gate)<225 then
      status:=3;
    else
      for i in 1:3 loop
        if abs(i-index)>.5 and (point-prior[i,1:2])*(point-prior[i,1:2])<225 then status:=3;end if;
      end for;
    end if;
  end checkPoint;
  discrete Real last(start=0,fixed=true);
  discrete Boolean pending;
  discrete Real anchor[2];
equation
  when sample(0,editPeriod) then
    last=request;
    pending=not initial() and request>pre(last);
    anchor={east,north}+reach[min(3,max(1,integer(target)))]*upwind;
    status=if pending then checkPoint({east,north},anchor,pre(stations),vessel,committee,target,pre(stage)) else pre(status);
    stations=if pending and status<1.5 then moveMark(pre(stations),target,{east,north},anchor) else pre(stations);
  end when;
end CourseEditor;
