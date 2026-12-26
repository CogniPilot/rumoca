within Rumoca.RigidBody.Flight;

// SPDX-License-Identifier: Apache-2.0

package Quadrotor "Motor lag, landing contact and quadrotor motion in body FLU"
  record Response "Aerodynamics, landing legs and motor response"
    Real dragArea[3] = {0.06, 0.08, 0.12};
    Real linearDrag[3] = {0.12, 0.12, 0.18};
    Real airDensity = 1.225;
    Real referenceArea = 0.1;
    Real damping[3] = {-0.2, -0.2, -0.1};
    Real stiffness = 3000;
    Real normalDamping = 150;
    Real tangentDamping = 25;
    Real spinUp = 0.0125;
    Real spinDown = 0.025;
    Real transition = 1.0;
  end Response;

  function motorRate "Smooth transition between faster spin up and slower coast down"
    input Real error;
    input Real meanRate;
    input Real halfDifference;
    input Real width;
    output Real acceleration;
  algorithm
    acceleration := (meanRate + halfDifference *
      (error / sqrt(error * error + width * width))) * error;
    annotation(Inline=true);
  end motorRate;

  function legOffsets "Order the landing contacts like the four rotor arms, in body FLU"
    input Real x, y, z;
    output Real legs[4,3];
  algorithm
    legs := [x, -y, z; -x, y, z; x, y, z; -x, -y, z];
  end legOffsets;

  function footForce "Unilateral contact with viscous tangential friction, in ENU"
    input Real depth;
    input Real velocity[3];
    input Real stiffness;
    input Real normalDamping;
    input Real tangentDamping;
    output Real force[3];
  algorithm
    force := if depth > 0 then
      {-tangentDamping * velocity[1], -tangentDamping * velocity[2],
        max(0, stiffness * depth - normalDamping * velocity[3])}
      else zeros(3);
    annotation(Inline=true);
  end footForce;

  record Setup "Quadrotor with principal axes aligned to the body"
    Real mass;
    Real gravity;
    Real inertia[3];
    Real arm;
    Real thrustCoefficient;
    Real spin[4];
    Real effectiveness[4,4] "Total thrust and FLU moments per rotor newton";
    Real legs[4,3];
    Response response;
  end Setup;

  function motionRate "Position, velocity, attitude, body rate, motor speeds and shaft angles"
    input Real state[21];
    input Real targetSpeed[4];
    input Real wind[3];
    input Real elevation;
    input Setup setup;
    output Real rate[21];
  protected
    Real velocity[3], attitude[4], omega[3], rotation[3,3], loads[4];
    Real force[3], torque[3], offset[3], depth, foot[3], contact[3];
    Real up, down;
  algorithm
    velocity := state[4:6];
    attitude := state[7:10];
    omega := state[11:13];
    rotation := LieGroups.SO3.Quat.to_DCM(attitude);
    loads := setup.effectiveness * (setup.thrustCoefficient * state[14:17].^2);
    force := {0,0,loads[1]} + Aerodynamics.drag(transpose(rotation)*wind-velocity,
      setup.response.dragArea, setup.response.airDensity, setup.response.linearDrag);
    torque := loads[2:4] + 4 * setup.response.referenceArea * setup.arm
      * setup.response.damping .* omega;
    for i in 1:4 loop
      offset := setup.legs[i,:];
      depth := elevation - (state[3] + rotation[3,:]*offset);
      if depth > 0 then
        foot := rotation * (velocity + cross(omega, offset));
        contact := transpose(rotation) * footForce(depth, foot, setup.response.stiffness,
          setup.response.normalDamping, setup.response.tangentDamping);
        force := force + contact;
        torque := torque + cross(offset, contact);
      end if;
    end for;
    rate[1:3] := rotation * velocity;
    rate[4:6] := force/setup.mass + transpose(rotation)*{0,0,-setup.gravity}
      - cross(omega, velocity);
    rate[7:10] := LieGroups.SO3.Quat.kinematics(attitude, omega)
      - (attitude * attitude - 1) * attitude;
    rate[11:13] := (torque - cross(omega, setup.inertia .* omega)) ./ setup.inertia;
    up := 1 / setup.response.spinUp;
    down := 1 / setup.response.spinDown;
    for i in 1:4 loop
      rate[13+i] := motorRate(targetSpeed[i] - state[13+i],
        (up+down)/2, (up-down)/2, setup.response.transition);
    end for;
    rate[18:21] := state[14:17] .* setup.spin;
  end motionRate;
end Quadrotor;
