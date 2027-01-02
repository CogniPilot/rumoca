within RumPakStd.Worlds;
package McAllisterPark "McAllister Park and the Wabash River in Lafayette, Indiana"
  extends Modelica.Icons.Package;
  constant Real latitude(unit="deg")=Layout.latitude "ENU origin latitude";
  constant Real longitude(unit="deg")=Layout.longitude "ENU origin longitude";
  constant Real ellipsoidHeight(unit="m")=Layout.ellipsoidHeight "ENU origin ellipsoidal height";
  constant Real navd88Height(unit="m")=Layout.navd88Height "ENU origin orthometric height";
  annotation(Documentation(info="<html>
<p>For bare-earth height use
<a href=\"modelica://RumPakStd.Worlds.McAllisterPark.surveyHeight\">surveyHeight</a>
with local east and north in metres.
<a href=\"modelica://RumPakStd.Worlds.McAllisterPark.World\">World</a> modifies the bed
near the river and supplies a separate surface level. The submerged shape is
illustrative.</p>
<p>The default current is zero. Set <code>currentENU</code> in m/s to prescribe flow in
the channel. The water field returns zero outside the banks and above the water.</p>
</html>"));
end McAllisterPark;
