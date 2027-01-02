within Rumoca.Marine.Harbor;
package LandingHeave "Waterplane and response of the pile-guided pontoon"
  constant Real stations[3,2]=[37.5,18.65;40,18.65;42.5,18.65] "ENU water samples [m]";
  constant Real freeboard=.54,frequency=4.6,damping=.72;
  constant Real low=-1.35,high=3.32 "Bottom and guide stops [m]";

  function meanLevel "Mean of the three waterplane samples"
    input Real west,center,east;
    output Real level;
  algorithm
    level:=(west+center+east)/3;
    annotation(Inline=true);
  end meanLevel;

  function equilibrium
    input Real level,offset,bottom,limit;
    output Real target;
  algorithm
    target:=min(limit,max(bottom,level+offset));
    annotation(Inline=true);
  end equilibrium;

  function acceleration "Hydrostatic restoring force over effective mass with soft guide stops"
    input Real deck,speed,target,omega,ratio,bottom,limit;
    output Real a;
  algorithm
    a:=omega^2*(target-deck)-2*ratio*omega*speed+
      160*(max(0,bottom-deck)-max(0,deck-limit));
    annotation(Inline=true);
  end acceleration;
  annotation(Documentation(info="<html>
<p>Average the three water levels with
<a href=\"modelica://Rumoca.Marine.Harbor.LandingHeave.meanLevel\">meanLevel</a>, then
use <a href=\"modelica://Rumoca.Marine.Harbor.LandingHeave.equilibrium\">equilibrium</a>
to add freeboard and clamp the target to the guide limits. At mean level zero, the
supplied geometry gives a target deck elevation of 0.54 m.</p>
<p><a href=\"modelica://Rumoca.Marine.Harbor.LandingHeave.acceleration\">acceleration</a>
models vertical motion only. It uses angular frequency in rad/s and a dimensionless
damping ratio. The guide stops apply a restoring acceleration when the deck travels
beyond a limit.</p>
</html>"));
end LandingHeave;
