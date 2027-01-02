within RumPakStd.Worlds;
package MovingCompany "Indoor stair flight and parcel handling course"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://RumPakStd.Worlds.MovingCompany.World\">World</a> to explore how
stair geometry affects parcel handling. The default route is straight. Set <code>route
= 1</code> for an elbow or <code>route = -1</code> for its mirror. Rise, run and width
are in metres.</p>
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Carton\">Carton</a> models the moving box. Its mass in kilograms and dimensions in metres determine the inertia calculated by the world.
</html>"));
end MovingCompany;
