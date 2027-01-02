within RumPakStd.Worlds.MovingCompany;
package Flight "Imported via rumoca-import-mjcf from Resources/Source/stairs.xml"
  constant Integer count=10;
  constant Real steps[10,7]={
    {0.160000,0,0.075000,0.160000,0.750000,0.075000,0},
    {0.480000,0,0.150000,0.160000,0.750000,0.150000,0},
    {0.800000,0,0.225000,0.160000,0.750000,0.225000,0},
    {1.120000,0,0.300000,0.160000,0.750000,0.300000,0},
    {1.440000,0,0.375000,0.160000,0.750000,0.375000,0},
    {1.760000,0,0.450000,0.160000,0.750000,0.450000,0},
    {2.080000,0,0.525000,0.160000,0.750000,0.525000,0},
    {2.400000,0,0.600000,0.160000,0.750000,0.600000,0},
    {2.720000,0,0.675000,0.160000,0.750000,0.675000,0},
    {3.040000,0,0.750000,0.160000,0.750000,0.750000,0}};
  annotation(Documentation(info="<html>
<p>The ten imported steps rise 0.15 m each over a horizontal run of 0.32 m per step. Each
row begins with the box centre and three half extents in metres. Since the boxes start
at floor level, the last top is at 1.50 m.</p>
<p><a href=\"modelica://RumPakStd.Worlds.MovingCompany.Checks.StairContacts\">StairContacts</a>
uses these boxes with the landing to check surface normals and contact points.
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.World\">World</a> uses the first row
to set its default dimensions.</p>
</html>"));
end Flight;
