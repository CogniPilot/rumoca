// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
model Carton "One dynamic ECS owner for a packed carton"
  extends Rumoca.Simulation.Robotics.Body;
  extends Rumoca.RigidBody.RigidBody6DOF(R(start=CartonGeometry.axes));
  Rumoca.Simulation.Robotics.ShellPort shell;
equation
  rendered.nLinks=0;
  rendered.pose.r=p;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(q);
  shell.position=p;
  shell.rotation=R;
  shell.velocity=v_w;
  shell.spin=R*omega;
  F_b=transpose(R)*shell.wrench[1:3];
  M_b=transpose(R)*shell.wrench[4:6];
end Carton;
