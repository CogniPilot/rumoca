within RumPakStd.Systems;
partial model SailingHelm "Manual helm and sheet controls shared by the monohull and catamaran"
  extends Rumoca.Simulation.Robotics.InteractiveScenario(
    system(sailVortexLattice=sailVortexLattice,manualHelm=1-autopilot,rudderInput=helm,trimInput=winch,
      vangInput=vang,downhaulInput=downhaul,outhaulInput=outhaul));
  input Real sailVortexLattice(min=0,max=2)=0 "Panel, steady or unsteady lattice";
  output Real activeSailAerodynamics=system.activeSailAerodynamics
    "Applied method after the vessel's conditioning check";
  input Real helm(min=-1,max=1)=0 "Port-positive helm";
  input Real winch(min=-1,max=1)=0 "Ease or haul the mainsheet";
  input Real autopilot(min=0,max=1)=0;
  input Real vang(min=0,max=1)=.5,downhaul(min=0,max=1)=.5,outhaul(min=0,max=1)=.65;
  output Real speed=system.signedLogSpeed;
  output Real course=mod(90-system.heading*180/Modelica.Constants.pi,360);
  output Real heel=system.heel;
  output Real apparent=system.cupSpeed;
  output Real angle=Rumoca.Marine.Sailing.SailingTactics.wrap(system.vane);
  output Real rudder=system.rudder;
  output Real payout=system.payout;
  output Real contact=system.contact;
  annotation(Documentation(info="<html>
<p>Extend this scenario and redeclare <code>PlatformType</code> with a
sailing system, as in the <a href=\"modelica://RumPakStd.Entities.PilothouseSloop.Sail\">Pilothouse Sloop</a>.
Manual steering is the default. Set <code>autopilot</code> to 1 to hand
control to the vessel.</p>
<p>In manual mode, use <code>helm</code> and <code>winch</code> from
&minus;1 to 1. Positive helm steers to port. Positive winch eases the
mainsheet and negative winch hauls it in. Watch <code>rudder</code> and
<code>payout</code> for the actual response.</p>
<p><code>course</code> is the compass heading in degrees clockwise from north.
<code>speed</code> is signed through-water speed. The apparent wind angle
<code>angle</code> is in radians.</p>
<p>Set <code>sailVortexLattice</code> to 0 for the panel method, 1 for
the steady lattice or 2 for the unsteady lattice. Read
<code>activeSailAerodynamics</code> to see which method the vessel used
after its conditioning check.</p>
</html>"));
end SailingHelm;
