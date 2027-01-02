within RumPakStd.Worlds.McAllisterPark;
package Layout "Survey reference for the park and surrounding farms"
  constant Real latitude(unit="deg")=40.44215 "ENU origin latitude";
  constant Real longitude(unit="deg")=-86.89060 "ENU origin longitude";
  constant Real ellipsoidHeight(unit="m")=124.524 "ENU origin ellipsoidal height";
  constant Real navd88Height(unit="m")=158.26 "ENU origin orthometric height";
  annotation(Documentation(info="<html>
<p>The local east, north, up frame starts at latitude 40.44215° and longitude −86.89060°.
Choose the origin height in the same datum as the survey samples. The origin is at
124.524 m ellipsoidal height and 158.26 m orthometric height in NAVD88. Mixing these
two references here introduces a 33.736 m vertical offset.</p>
</html>"));
end Layout;
