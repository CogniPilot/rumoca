within RumPakStd.Entities.F16;
package LieState "Local coordinates for the F-16 extended pose, body rates and actuators"
  import ExtendedPose=Rumoca.LieGroups.SE23.Quat;

  function retract "Apply a body-local extended-pose perturbation and additive rate and actuator errors"
    input Real reference[17] "Extended pose, angular velocity, then actuator states";
    input Real delta[16] "Body-local position, velocity, attitude, angular velocity, then actuator perturbations";
    output Real state[17];
  algorithm
    state:=cat(1,ExtendedPose.product(reference[1:10],ExtendedPose.exp_map(delta[1:9])),
      reference[11:17]+delta[10:16]);
  end retract;

  function difference "Measure the state in the local tangent coordinates of the supplied reference"
    input Real reference[17];
    input Real state[17];
    output Real delta[16];
  algorithm
    delta:=cat(1,ExtendedPose.log_map(ExtendedPose.product(
      ExtendedPose.inverse(reference[1:10]),state[1:10])),state[11:17]-reference[11:17]);
  end difference;
end LieState;
