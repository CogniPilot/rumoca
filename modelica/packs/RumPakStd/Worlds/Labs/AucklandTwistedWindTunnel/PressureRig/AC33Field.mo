within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model AC33Field "Midpoint streamlines with speed and travel time on the steady field"
  input Real corners[40,4,3],gamma[40],wire[8],jet(start=7.284),seed[3];
  output Real path[53,3],speed[53],travel[53];
protected
  function sampleField
  input Real corners[40,4,3],gamma[40],wire[8],jet,seed[3];
  output Real path[53,3],speed[53],travel[53];
protected
  Real a[40,3],b[40,3],core[40],u[3],mid[3],midSpeed;
algorithm
  (a,b,core):=AC33Air.filaments(corners);
  path[1,:]:=seed;
  travel[1]:=0;
  for i in 1:53 loop
    u:=AC33Air.velocity(path[i,:],a,b,core,gamma,jet,wire);
    speed[i]:=sqrt(u*u);
    if i<53 then
      mid:=path[i,:]+.055*u/max(.001,speed[i]);
      u:=AC33Air.velocity(mid,a,b,core,gamma,jet,wire);
      midSpeed:=max(.001,sqrt(u*u));
      path[i+1,:]:=path[i,:]+.11*u/midSpeed;
      travel[i+1]:=travel[i]+.11/midSpeed;
    end if;
  end for;
  end sampleField;
equation
  (path,speed,travel)=sampleField(corners,gamma,wire,jet,seed);
end AC33Field;
