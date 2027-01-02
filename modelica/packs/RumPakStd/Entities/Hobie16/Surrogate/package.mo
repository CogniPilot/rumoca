within RumPakStd.Entities.Hobie16;
package Surrogate "Sampled neural approximation of the detailed Hobie 16"
  constant Real rakes[2]={.112,atan((2.26-.44+(5.85-.443)*tan(.112))/(5.85-.75))};
  constant Real dt(unit="s")=Trained.step "Sample period shared by every hull and rig";
  constant Real atRest[28]={.45,0,0,0,0,0,.2,0,0,.17,.17,0,0,.17,.04,0,0,
    .07816179,.56174685,.32,.32,.35,.53,0,0,0,.12,0} "Harbor launch state in body axes";
  annotation(Documentation(info="<html>
<p>The learned model advances once per 1/60 s.
<a href=\"modelica://RumPakStd.Entities.Hobie16.Surrogate.Replay\">Replay</a> takes 11 weather
and 18 command values. Preserve all 47 state entries between updates, including the 16
recurrent coordinates.</p>
</html>"));
end Surrogate;
