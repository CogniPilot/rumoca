within Rumoca.Simulation;
package Systems "Temporary aliases to Core and Robotics while each owner moves their files; removed before the PR"
  extends Modelica.Icons.Package;
  model Render = Core.Systems.Render;
  model Altimetry = Robotics.Systems.Altimetry;
  model Collision = Robotics.Systems.Collision;
  function sphereContact = Robotics.Systems.sphereContact;
end Systems;
