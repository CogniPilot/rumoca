within RumPakStd.Worlds.AucklandTwistedWindTunnel;
package TwistWires "Lateral commands to the eight trailing-edge wires on the Auckland vane bank"
  constant Real chord=.60;
  function displacement
    input Real height,wire[8] "Lateral wire offsets in metres, bottom to top";
    output Real dy;
  protected
    Real fraction;
    Integer lo;
  algorithm
    fraction:=min(7,max(0,height/.5));
    lo:=min(7,1+integer(floor(fraction)));
    dy:=wire[lo]+(fraction-(lo-1))*(wire[lo+1]-wire[lo]);
  end displacement;
  function direction
    input Real height,wire[8];
    output Real d[3];
  protected
    Real slope;
  algorithm
    // A quadratic chord line has a fixed leading-edge tangent and the commanded trailing offset.
    slope:=2*displacement(height,wire)/chord;
    d:={1,slope,0}/sqrt(1+slope^2);
  end direction;
  function panelAir
    input Real corners[:,4,3],jet,wire[8];
    output Real air[size(corners,1),3];
  algorithm
    for i in 1:size(corners,1) loop
      air[i,:]:=jet*direction(.25*(corners[i,1,3]+corners[i,2,3]+corners[i,3,3]+corners[i,4,3]),wire);
    end for;
  end panelAir;
  annotation(Documentation(info="<html>
<p>Specify eight lateral offsets in metres from the bottom wire to the top.
<a href=\"modelica://RumPakStd.Worlds.AucklandTwistedWindTunnel.TwistWires.displacement\">displacement</a>
interpolates every 0.5 m from 0 to 3.5 m and holds the end values outside this range.
The vane chord is 0.60 m.</p>
<p><a href=\"modelica://RumPakStd.Worlds.AucklandTwistedWindTunnel.TwistWires.panelAir\">panelAir</a>
evaluates the jet at the mean height of each panel's four corners. With all offsets
zero each row is <code>{jet,0,0}</code>.</p>
</html>"));
end TwistWires;
