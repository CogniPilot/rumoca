// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
model BodyShapes "One frame's collision geometry and reaction at the frame origin"
  import Rumoca.Collision.sceneWrench;
  import Rumoca.MultiBodyLie.{Forces,Interfaces,Types};
  extends ShapeBatch;
  parameter Integer entity(min=0)=0 "Owning entity, zero when unspecified";
  parameter Integer link(min=0)=0 "Link index, zero for the root";
  parameter Motion motion=Motion.Dynamic;
  parameter Boolean useWorldContacts=false annotation(Evaluate=true);
  input Real worldLoad[6]=zeros(6) "Assembled ENU force and moment at frame_a";
  input Real v0[3](each unit = "m/s") "Velocity of the frame_a origin, world frame";
  outer Scene scene "The scene whose static shapes, materials and groups this body collides with";
  Interfaces.Frame_a frame_a;
  Forces.WorldForceAndTorque wrench(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
  Real f[3](each unit = "N") "Total contact force, world frame";
  Real tau[3](each unit = "N.m") "Total contact torque about the frame_a origin, world frame";
initial equation
  if not useWorldContacts then
    for i in 1:n loop
      assert(material[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
      assert(group[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
    end for;
  end if;
equation
  connect(frame_a, wrench.frame_b);
  if useWorldContacts then
    f=worldLoad[1:3];
    tau=worldLoad[4:6];
  elseif motion==Motion.Dynamic then
    (f, tau) = sceneWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0, kind, r, T, size, material, group,
      scene.staticKind, scene.staticR, scene.staticT, scene.staticMaterial, scene.staticGroup,
      scene.k, scene.d, scene.mu, scene.eps, scene.v_eps, scene.collides);
  else
    f=zeros(3);
    tau=zeros(3);
  end if;
  wrench.force = f;
  wrench.torque = tau;
end BodyShapes;
