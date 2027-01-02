within RumPakStd.Worlds.Ocean.Harbor;
package SurveyRays "Ray tests for the surveyed harbor geometry"
  function intersectsBounds "Conservative subtree test over the sensor near and far planes"
    input Real o[3],d[3],low[3],high[3],limit;
    output Boolean hit;
  protected Real entry,exitDistance;
  algorithm
    (entry,exitDistance):=Rumoca.Collision.slabInterval(o,d,low,high,1e-15);
    hit:=exitDistance>=max(.08,entry) and entry<=limit;
  end intersectsBounds;
  function plateRange "Closest entry or exit of an oriented solid; ranges are in metres"
    input Real o[3],d[3],center[3],halfExtent[3],worldToBox[3,3],limit;
    output Real distance;
  protected Real entry,exitDistance,hit;
  algorithm
    (entry,exitDistance):=Rumoca.Collision.slabInterval(worldToBox*(o-center),worldToBox*d,-halfExtent,halfExtent,1e-9);
    hit:=if entry>=.08 then entry else exitDistance;
    distance:=if exitDistance>=entry and hit>=.08 then min(limit,hit) else limit;
  end plateRange;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.SurveyRays.intersectsBounds\">intersectsBounds</a>
checks whether a ray can reach a region of the survey. Use
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.SurveyRays.plateRange\">plateRange</a>
for an oriented box. Supply a unit direction, a world-to-box rotation and half extents
in metres.</p>
<p>If the entry lies closer than 0.08 m, the calculation considers the exit instead. The
result is capped at the supplied range limit, which is also returned for a miss.</p>
</html>"));
end SurveyRays;
