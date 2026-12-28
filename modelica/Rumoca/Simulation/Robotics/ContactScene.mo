within Rumoca.Simulation.Robotics;
partial model ContactScene "The static shapes of the world, the materials and the groups that may collide"
  import ShapeKind = Rumoca.Collision.ShapeKind;
  parameter Integer nStatic(min = 0) = 0 "Number of static shapes";
  parameter Integer staticEntity[nStatic](each min=0)={i for i in 1:nStatic} "Owning entity for each fixed shape";
  parameter Integer staticShape[nStatic](each min=1)=fill(1,nStatic) "Local shape index within a fixed entity";
  parameter Integer nMaterials(min = 1) = 1 "Number of materials";
  parameter Integer nGroups(min = 1) = 1 "Number of collision groups";
  parameter ShapeKind staticKind[nStatic] = fill(ShapeKind.Plane, nStatic)
    "Kind of each fixed shape";
  parameter Real staticR[nStatic, 3](each unit = "m") = zeros(nStatic, 3) "Origin of each static shape, world frame";
  parameter Real staticT[nStatic, 3, 3] = fill([1.0,0,0;0,1,0;0,0,1], nStatic)
    "Rotation from the world frame to each static shape's frame";
  parameter Real staticSize[nStatic, 3](each unit = "m") = zeros(nStatic, 3)
    "Dimensions of each static shape; their meaning is given by the kind";
  parameter Integer staticMaterial[nStatic](each min = 1) = ones(nStatic) "Material row of each static shape";
  parameter Integer staticGroup[nStatic](each min = 1) = ones(nStatic) "Collision group of each static shape";
  parameter Real k[nMaterials](each unit = "N/m") = fill(1e5, nMaterials) "Contact stiffness of each material";
  parameter Real d[nMaterials](each unit = "s/m") = fill(0.5, nMaterials) "Hunt-Crossley damping of each material";
  parameter Real mu[nMaterials] = fill(0.8, nMaterials) "Friction coefficient of each material";
  parameter Real eps[nMaterials](each unit = "m") = fill(1e-4, nMaterials) "Penetration smoothing of each material";
  parameter Real v_eps[nMaterials](each unit = "m/s") = fill(0.01, nMaterials)
    "Friction regularization speed of each material";
  parameter Boolean collides[nGroups, nGroups] = fill(true, nGroups, nGroups)
    "collides[i, j] = true when a shape of group i may touch a shape of group j; must be symmetric";
initial equation
  for i in 1:nStatic loop
    assert(staticMaterial[i] <= nMaterials, "A static shape names a material row the scene does not have");
    assert(staticGroup[i] <= nGroups, "A static shape names a collision group the scene does not have");
  end for;
  for i in 1:nGroups loop
    for j in 1:nGroups loop
      assert(collides[i, j] == collides[j, i], "The collides matrix of a scene must be symmetric");
    end for;
  end for;
end ContactScene;
