within RumPakStd.Systems;
model AirMatchPilot "Arcade opponent or patrol commands for an airborne pilot"
  input Real bearing "Wrapped compass bearing of the game marker relative to the nose";
  input Real separation(unit="m") "Horizontal range to the marker";
  input Real vertical(unit="m") "Marker height above the player";
  input Real height(unit="m") "Terrain clearance";
  input Real view "Cosine between the view axis and game marker";
  input Real patrol "Loiter about the marker";
  input Real turn "Direction selected for a break or holding turn";
  input Real animationTime(unit="s");
  input Real interval(unit="s"), previousLock, available, masked, incoming;
  output Real progress, tone "Game cue index, silent, tracking, locked or incoming";
  output Real bankRef(unit="rad"), pathRef(unit="rad"), speedRef(unit="m/s");
  output Real locked, close;
protected
  Real distance(unit="m") "Direct distance between the two game pieces";
  Real hold, turnError, clearance, targetPath, passing, bankLimit, extend;
equation
  hold=turn*(1.57079632679-atan2(separation-1350,700));
  passing=min(1,max(0,(610-separation)/290))*(1-patrol);
  turnError=atan2(sin(bearing+hold*patrol),cos(bearing+hold*patrol));
  clearance=min(1,max(0,(390-height)/160));
  bankLimit=1.265-0.90*clearance;
  // Stagger the exits from a sustained turn so two players cannot mirror
  // each other indefinitely. Close encounters and orbiting take precedence.
  extend=(1-patrol)*min(1,max(0,(separation-475)/420))*
    min(1,max(0,(sin(0.163*animationTime+1.3*turn)-0.44)*5))*
    min(1,max(0,(animationTime-24)/3));
  bankRef=(1-extend)*min(bankLimit,max(-bankLimit,1.88*turnError+turn*passing))+
    extend*turn*0.08;
  targetPath=0.86*atan2(vertical,max(470,separation))+
    (1-patrol)*0.036*sin(0.43*animationTime);
  pathRef=clearance*0.18+(1-clearance)*min(0.17,max(-0.16,targetPath));
  speedRef=151+29*extend+28*patrol+26*max(0,min(1,(separation-1450)/1700));
  // Only build the cue while the marker stays in the central playing area.
  // This is an arcade difficulty setting, not a physical probability.
  distance=sqrt(separation^2+vertical^2);
  locked=noEvent(if patrol<0.5 and view>0.985 and distance>350 and distance<2550
    and height>=15 then 1 else 0);
  progress=noEvent(if locked>0 and available>0 and masked<0.5 then
    min(1,previousLock+interval/1.15) else 0);
  tone=noEvent(if incoming>0 then 3 else if progress>=1 then 2 else if progress>0 then 1 else 0);
  close=noEvent(if patrol<0.5 and view>0.987 and separation<870 then 1 else 0);
  annotation(Documentation(info="<html>
<p>Low-fidelity model for game purposes only. Unsuitable for flight training,
operational planning, weapons evaluation, or real-world use.</p>
<p>At each animation update, supply the game marker's relative bearing
in radians, horizontal separation and vertical offset in metres, and
the cosine of its angle from the view axis. Set <code>patrol</code> to 1
to circle the marker. The game consumes <code>bankRef</code> and
<code>pathRef</code> in radians and <code>speedRef</code> in m/s.</p>
<p>Start <code>previousLock</code> at zero. For each subsequent update,
feed back the preceding <code>progress</code> and set <code>interval</code>
to the elapsed seconds. The <code>tone</code> index selects silence (0),
tracking (1), locked (2) or incoming (3).</p>
</html>"));
end AirMatchPilot;
