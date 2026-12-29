within RumPakStd.Entities;
package Hobie16 "Automated full-size Hobie 16 with a 60 kg two-axis ballast carriage"
  extends Modelica.Icons.Package;
  constant Real keelStations[7]={-2.555,-1.9,-.9,.15,1.12,1.95,2.555};
  constant Real hullWidths[7]={.09,.156,.185,.184,.155,.093,.009};
  constant Real hullOffset=1.02;
  annotation(Documentation(info="<html><p>Simulate Plant for the instrumented catamaran. The <a href=\"modelica://RumPakStd.Entities.Hobie16/Resources/Visualization/hobie-rigged.glb\">rigged visual asset</a> uses metres. The <a href=\"modelica://RumPakStd.Entities.Hobie16/Resources/Visualization/sail-appearance.json\">sail appearance</a> declares woven fabric and the race-number print area for each moving sail.</p><p>The <a href=\"modelica://RumPakStd.Worlds.City.HobiePlacement\">City placement</a> declares a <a href=\"modelica://RumPakStd.Entities.Hobie16/Resources/Visualization/hobie-rigged.glb\">rigged GLB</a> for its Render System. The asset includes the mast, mainsail and jib.</p></html>"));
end Hobie16;
