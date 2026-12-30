within RumPakStd.Entities.F16;
model FlightDirector "Follow the selected participant until a manual selection, loss or result"
  input Real selected "The spectator chose the current subject";
  input Real watching "A timed shot is active";
  input Real loss "The timed shot follows a lost aircraft";
  input Real age(unit="s") "Committed simulation time since the last cut";
  input Real health(min=0, max=100);
  input Real finished "The match has a result";
  input Real request "A live subject was selected manually";
  input Real available "Another subject is still flying";
  output Real manual, active, showingLoss, advance, restart;
protected
  Real lost, result;
equation
  lost=noEvent(if health<=0 and loss<=0 then 1 else 0);
  result=noEvent(if selected<=0 and finished>0 and watching<=0 then 1 else 0);
  advance=noEvent(if request<=0 and lost<=0 and watching>0 and available>0
    and age>=(if loss>0 then 3.6 else 7.0) then 1 else 0);
  restart=noEvent(if request>0 then 0 else max(advance,max(lost,result)));
  manual=noEvent(if request>0 then 1 else if lost>0 then 0 else selected);
  active=noEvent(if request>0 then 0 else max(watching,restart));
  showingLoss=noEvent(if request>0 or advance>0 then 0 else max(lost,loss));
end FlightDirector;
