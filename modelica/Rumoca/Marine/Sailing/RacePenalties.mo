// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
model RacePenalties "Calls and turns outstanding for one entrant, sampled with the contact loads"
  parameter Real callPeriod(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  parameter Integer nMarks(min=1)=3,nPeers(min=0)=0;
  parameter Real length(unit="m")=5.04;
  input Real position[2],heading,speed,upwind;
  input Integer stage;
  input Real countdown;
  input Real startSignal=0 "New scheduled start clears penalties from the previous race";
  input Real marks[nMarks,2],markLoad[nMarks];
  input Real traffic[nPeers,9]=zeros(nPeers,9),peerLoad[nPeers]=zeros(nPeers);
  discrete output Real owed(start=0,fixed=true) "Full turns required before finishing";
  discrete output Real degrees(start=0,fixed=true) "Progress on the current turn";
  output Real allowed=if owed>0 then 0 else 1;
  output Boolean clear(start=false,fixed=true);
protected
  constant Real full=2*Modelica.Constants.pi;
  discrete Integer lastStage(start=0,fixed=true);
  discrete Real lastPosition[2](each start=0,each fixed=true),lastHeading(start=0,fixed=true);
  discrete Real contact[nPeers](each start=0,each fixed=true);
  discrete Real mark[nMarks](each start=0,each fixed=true);
  discrete Real lastStart(start=0,fixed=true);
  discrete Boolean newStart;
  discrete Real delta,stepDistance,rotation(start=0,fixed=true),distance(start=0,fixed=true);
  discrete Real call,turnAngle,path;
  discrete Boolean turning,completed,racing;
equation
  when sample(0,callPeriod) then
    clear=SailingTactics.roomToTurn(position,traffic,marks);
    lastPosition=position;
    lastHeading=heading;
    // A hull can bounce on a mark. Rearm only once it has sailed clear.
    mark={if markLoad[i]>1 then markLoad[i] elseif
      (position-marks[i,:])*(position-marks[i,:])<length^2 then pre(mark[i]) else 0 for i in 1:nMarks};
    // Wave motion can unload a hull for several contact ticks during one incident.
    contact={if peerLoad[i]>10 then peerLoad[i] elseif traffic[i,1]>.5 and
      (position-traffic[i,2:3])*(position-traffic[i,2:3])<(length+1)^2 then pre(contact[i])
      else 0 for i in 1:nPeers};
    lastStart=startSignal;
    newStart=abs(startSignal-pre(lastStart))>1e-6;
    lastStage=stage;
    racing=(pre(lastStage)>0 and pre(lastStage)<5) or (pre(lastStage)==0 and countdown<=240);
    call=if initial() or newStart or not racing then 0 else SailingTactics.newBreach(position,heading,upwind,
      traffic,{if pre(contact[i])<=10 then contact[i] else 0 for i in 1:nPeers},zeros(nPeers),
      max({if pre(mark[i])<=1 then mark[i] else 0 for i in 1:nMarks}),0);
    delta=SailingTactics.wrap(heading-pre(lastHeading));
    stepDistance=sqrt((position-pre(lastPosition))*(position-pre(lastPosition)));
    // A tack can briefly stop the boat at head to wind. Keep the arc it
    // already sailed, without awarding angle or distance for a stationary spin.
    turning=not newStart and pre(owed)>0 and call<.5 and clear and abs(delta)<.65;
    turnAngle=if not turning then 0 elseif abs(speed)<.30 then pre(rotation) else pre(rotation)+delta;
    path=if not turning then 0 elseif abs(speed)<.30 then pre(distance) else pre(distance)+stepDistance;
    completed=abs(turnAngle)>=full-.05 and path>1;
    owed=if newStart then 0 else pre(owed)+call-(if completed then 1 else 0);
    rotation=if completed then 0 else turnAngle;
    distance=if completed then 0 else path;
    degrees=abs(rotation)*360/full;
  end when;
end RacePenalties;
