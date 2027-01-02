within Rumoca.Marine.Environment;
package Current "Residual, tidal and wind-driven water velocity"
  constant Real profile[3,3]=[0,.26,.07;8,.19,.04;16,.08,.02];
  function residualAtDepth "East and north components share one clamped depth interval"
    input Real levels[:,3] "Increasing depth, east and north flow";
    input Real depth(unit="m");
    output Real residual[2](each unit="m/s");
  protected
    Integer n;
    Real z,fraction;
  algorithm
    n:=size(levels,1);
    z:=min(max(depth,levels[1,1]),levels[n,1]);
    residual:=levels[n,2:3];
    for i in 1:n-1 loop
      if z<=levels[i+1,1] then
        fraction:=(z-levels[i,1])/(levels[i+1,1]-levels[i,1]);
        residual:=levels[i,2:3]+fraction*(levels[i+1,2:3]-levels[i,2:3]);
        return;
      end if;
    end for;
    annotation(Documentation(info="<html>
<p>Give at least one row, with strictly increasing depths in metres followed by east and
north velocity in m/s. The function interpolates both components linearly and holds
the nearest endpoint outside the sampled range.</p>
<p>With the supplied <code>profile</code>, a depth of 4 m gives
<code>{0.225,0.055}</code> m/s and a depth of 20 m gives <code>{0.08,0.02}</code> m/s.</p>
</html>"));
  end residualAtDepth;

  function shelterAt
    input Real pos[3](each unit="m") "Position in the reference wreck scene, ENU";
    output Real shelter;
  algorithm
    shelter:=1-.78*(.5+.5*tanh(pos[1]-1))*(.5+.5*tanh(28-pos[1]))*(.5+.5*tanh(4-abs(pos[2])))*(.5+.5*tanh(-6-pos[3]));
  end shelterAt;
  function meanVelocity
    input Real z(unit="m"),tide(unit="m"),wind(unit="m/s"),bearing(unit="rad");
    input Real tidalEast(unit="m/s"),residual[2](each unit="m/s"),shelter "ENU residual and local speed multiplier";
    output Real velocity[3](each unit="m/s") "Mean water velocity in ENU";
  algorithm
    velocity:=shelter*({residual[1]+tidalEast,residual[2],0}+
      .014*wind*exp(min(0,z-tide)/2.2)*{cos(bearing),sin(bearing),0});
    annotation(Documentation(info="<html>
<p>The wind contribution points along the bearing in radians measured from east toward
north. Its surface speed is 1.4% of the wind speed and decays exponentially with depth
on a 2.2 m scale. The shelter factor multiplies the entire horizontal current. The
vertical component is zero.</p>
<p>At the surface with no tide-driven or residual flow, wind 10 m/s, bearing zero and
shelter 1, the result is <code>{0.14,0,0}</code> m/s.</p>
</html>"));
  end meanVelocity;
  annotation(Documentation(info="<html>
<p>Build a mean current from a depth profile, an eastward tidal component and a wind
contribution.
<a href=\"modelica://Rumoca.Marine.Environment.Current.residualAtDepth\">residualAtDepth</a>
takes depth positive down.
<a href=\"modelica://Rumoca.Marine.Environment.Current.meanVelocity\">meanVelocity</a>
takes elevation positive up and a separate tide level.</p>
<p>For example, 4 m below a tide level of 1 m corresponds to depth 4 m and elevation −3
m.</p>
</html>"));
end Current;
