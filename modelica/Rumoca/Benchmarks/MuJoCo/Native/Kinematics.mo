// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package Kinematics "Forward kinematics of awake rigid bodies in native order"
  function worldFrames "Evaluate body and joint frames from the generalized positions"
    input Real coordinates[:];
    input Real reference[size(coordinates, 1)];
    input Integer parent[:] "Body 1 is the world, and each child follows its parent";
    input Integer firstJoint[size(parent, 1)];
    input Integer jointCount[size(parent, 1)];
    input Integer jointType[:] "Free, ball, slide and hinge are 0 through 3";
    input Integer firstPosition[size(jointType, 1)];
    input Real localPosition[size(parent, 1), 3];
    input Real localOrientation[size(parent, 1), 4];
    input Real localAnchor[size(jointType, 1), 3];
    input Real localAxis[size(jointType, 1), 3];
    output Real position[size(parent, 1), 3];
    output Real orientation[size(parent, 1), 4];
    output Real rotation[size(parent, 1), 3, 3];
    output Real anchor[size(jointType, 1), 3];
    output Real axis[size(jointType, 1), 3];
  protected
    Integer nBody = size(parent, 1);
    Integer nJoint = size(jointType, 1);
    Integer j;
    Integer first;
    Integer ancestor;
    Integer kind;
    Boolean freeBody;
    Real p[3];
    Real q[4];
    Real jointRotation[4];
  algorithm
    assert(nBody >= 1, "The world body is required");
    position := zeros(nBody, 3);
    orientation := zeros(nBody, 4);
    orientation[1, 1] := 1;
    rotation := zeros(nBody, 3, 3);
    rotation[1, :, :] := identity(3);
    anchor := zeros(nJoint, 3);
    axis := zeros(nJoint, 3);

    for body in 2:nBody loop
      j := firstJoint[body];
      freeBody := false;
      if jointCount[body] == 1 then
        freeBody := jointType[j] == 0;
      end if;
      if freeBody then
        first := firstPosition[j];
        p := coordinates[first:first + 2];
        q := Quaternion.normalize(coordinates[first + 3:first + 6]);
        anchor[j, :] := p;
        axis[j, :] := localAxis[j, :];
      else
        ancestor := parent[body];
        p := localPosition[body, :];
        q := localOrientation[body, :];
        if ancestor > 1 then
          p := BLAS.multiply3(rotation[ancestor, :, :], p) + position[ancestor, :];
          q := Quaternion.compose(orientation[ancestor, :], q);
        end if;
        for offset in 0:nJoint - 1 loop
          if offset >= jointCount[body] then
            break;
          end if;
          j := firstJoint[body] + offset;
          first := firstPosition[j];
          kind := jointType[j];
          axis[j, :] := Quaternion.rotate(q, localAxis[j, :]);
          anchor[j, :] := Quaternion.rotate(q, localAnchor[j, :]) + p;
          if kind == 2 then
            p := p + axis[j, :]*(coordinates[first] - reference[first]);
          else
            assert(kind == 1 or kind == 3, "Only a sole joint of a body may be free");
            if kind == 1 then
              jointRotation := Quaternion.normalize(
                {coordinates[first], coordinates[first + 1], coordinates[first + 2], coordinates[first + 3]});
            else
              jointRotation := Quaternion.axisAngle(localAxis[j, :], coordinates[first] - reference[first]);
            end if;
            q := Quaternion.compose(q, jointRotation);
            p := anchor[j, :] - Quaternion.rotate(q, localAnchor[j, :]);
          end if;
        end for;
      end if;
      position[body, :] := p;
      orientation[body, :] := Quaternion.normalize(q);
      rotation[body, :, :] := Quaternion.rotationMatrix(orientation[body, :]);
    end for;
  end worldFrames;

  function attachedPosition "Map a point at a body or inertial frame into world coordinates"
    input Real bodyPosition[3], bodyRotation[3, 3], inertialPosition[3];
    input Real localPosition[3];
    input Integer alignment "Native same-frame flag";
    output Real position[3];
  algorithm
    if alignment == 1 then
      position := bodyPosition;
    elseif alignment == 2 then
      position := inertialPosition;
    else
      position := BLAS.multiply3(bodyRotation, localPosition) + bodyPosition;
    end if;
  end attachedPosition;

  function inertialFrames "Map the local principal frames into world coordinates"
    input Real position[:, 3];
    input Real orientation[size(position, 1), 4];
    input Real rotation[size(position, 1), 3, 3];
    input Real localCenter[size(position, 1), 3];
    input Real localOrientation[size(position, 1), 4];
    input Integer alignment[size(position, 1)] "Native flags for unaligned, body-aligned or body rotation only";
    output Real center[size(position, 1), 3];
    output Real principalOrientation[size(position, 1), 4];
    output Real principalRotation[size(position, 1), 3, 3];
  algorithm
    center := position;
    principalOrientation := orientation;
    principalRotation := rotation;
    for body in 2:size(position, 1) loop
      assert(alignment[body] == 0 or alignment[body] == 1 or alignment[body] == 3,
        "Invalid native body inertial-frame alignment");
      center[body, :] := attachedPosition(position[body, :], rotation[body, :, :],
        position[body, :], localCenter[body, :], alignment[body]);
      if alignment[body] == 0 then
        principalOrientation[body, :] := Quaternion.compose(orientation[body, :], localOrientation[body, :]);
        principalRotation[body, :, :] := Quaternion.rotationMatrix(principalOrientation[body, :]);
      end if;
    end for;
  end inertialFrames;

  annotation(Documentation(info = "<html>
<p>Uses the parent rotation matrix for the local body translation and
the quaternion-vector operation for joint axes and anchors. The two
operations have different rounding. Free bodies copy translation from
their position coordinates. Body 1 is the world.</p>
<p>Follows the awake, non-mocap path in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_smooth.c#L42\">MuJoCo 4.1.0</a>.
The inertial frame flags reuse aligned positions and orientations.</p>
</html>"));
end Kinematics;
