// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package KinematicBranches "Independent root-to-leaf kinematics for a rigid tree"
  import Quat = Rumoca.LieGroups.SO3.Quat;

  function depths "One-based depth of each body in a parent-first tree"
    input Integer parent[:];
    output Integer depth[size(parent,1)];
  algorithm
    assert(size(parent,1) >= 1, "Expected a root body");
    assert(parent[1] == 0, "The root must have parent zero");
    depth := ones(size(parent,1));
    for i in 2:size(parent,1) loop
      assert(parent[i] >= 1 and parent[i] < i, "Expected parent-first ordering");
      depth[i] := depth[parent[i]] + 1;
    end for;
  end depths;

  function leaves "Mark bodies with no children"
    input Integer parent[:];
    output Boolean leaf[size(parent,1)];
  algorithm
    leaf := fill(true,size(parent,1));
    for i in 2:size(parent,1) loop
      leaf[parent[i]] := false;
    end for;
  end leaves;

  function paths "List each branch from root to leaf, with zero padding"
    input Integer parent[:];
    input Integer depth[size(parent,1)];
    input Boolean leaf[size(parent,1)];
    input Integer branchCount;
    input Integer width;
    output Integer path[branchCount,width];
  protected
    Integer branch;
    Integer body;
  algorithm
    assert(branchCount == sum(if leaf[i] then 1 else 0 for i in 1:size(parent,1)),
      "The branch count must match the leaves");
    assert(width >= max(depth), "The branch width must cover the deepest body");
    path := zeros(branchCount,width);
    branch := 0;
    for i in 1:size(parent,1) loop
      if leaf[i] then
        branch := branch + 1;
        body := i;
        for k in width:-1:1 loop
          if k <= depth[i] then
            path[branch,k] := body;
            body := parent[body];
          end if;
        end for;
      end if;
    end for;
  end paths;

  function owners "Choose one branch to publish each body pose"
    input Integer path[:,:];
    input Integer bodies;
    output Integer owner[bodies];
  protected
    Integer body;
  algorithm
    owner := zeros(bodies);
    for branch in 1:size(path,1) loop
      for k in 1:size(path,2) loop
        body := path[branch,k];
        if body > 0 then
          if owner[body] == 0 then
            owner[body] := branch;
          end if;
        end if;
      end for;
    end for;
  end owners;

  function pose "Evaluate branch poses and select the owning branch for each body"
    input Integer path[:,:];
    input Integer depth[:];
    input Integer owner[size(depth,1)];
    input Real offset[size(depth,1)-1,3];
    input Real localRotation[size(depth,1)-1,4] "Unit quaternions from child body to parent body";
    input Real rootPosition[3];
    input Real rootRotation[4] "Unit quaternion from root body to world";
    output Real position[size(depth,1),3];
    output Real rotation[size(depth,1),3,3];
  protected
    Real poses[size(path,1),7*size(path,2)];
    Integer start;
  algorithm
    poses := branchPoses(path,offset,localRotation,rootPosition,rootRotation);
    position := zeros(size(depth,1),3);
    rotation := zeros(size(depth,1),3,3);
    for i in 1:size(depth,1) loop
      start := 7*(depth[i]-1);
      position[i,:] := poses[owner[i],start+1:start+3];
      rotation[i,:,:] := Quat.to_DCM(poses[owner[i],start+4:start+7]);
    end for;
    annotation(Documentation(info="<html><p>Each branch carries a position and unit quaternion from the root to its leaf. The runtime can execute branches concurrently because they write to separate results. Shared ancestors are evaluated independently. A designated branch supplies each published pose, and its quaternion is converted to a rotation matrix once.</p><p>The root-to-leaf work distribution follows <a href=\"https://github.com/google-deepmind/mujoco_warp/blob/main/mujoco_warp/_src/smooth.py\">MuJoCo Warp</a>.</p></html>"));
  end pose;

protected
  function branchPoses "Evaluate all independent branches"
    input Integer path[:,:];
    input Real offset[:,3];
    input Real localRotation[size(offset,1),4];
    input Real rootPosition[3];
    input Real rootRotation[4];
    output Real poses[size(path,1),7*size(path,2)];
  algorithm
    poses := {branchPose(path[i,:],offset,localRotation,rootPosition,rootRotation)
      for i in 1:size(path,1)};
  end branchPoses;

  function branchPose "Walk one branch in parent order"
    input Integer path[:];
    input Real offset[:,3];
    input Real localRotation[size(offset,1),4];
    input Real rootPosition[3];
    input Real rootRotation[4];
    output Real poses[7*size(path,1)];
  protected
    Integer joint;
    Integer start;
    Real current[7];
  algorithm
    poses := zeros(7*size(path,1));
    current := cat(1,rootPosition,rootRotation);
    poses[1:7] := current;
    for k in 2:size(path,1) loop
      if path[k] == 0 then
        break;
      end if;
      joint := path[k]-1;
      start := 7*(k-1);
      current := childPose(current,offset[joint,:],localRotation[joint,:]);
      poses[start+1:start+7] := current;
    end for;
  end branchPose;

  function childPose "Apply the parent-first kinematics to one packed pose"
    input Real parent[7];
    input Real offset[3];
    input Real localRotation[4];
    output Real pose[7];
  protected
    Real turn[3];
  algorithm
    turn := 2*cross(parent[5:7],offset);
    pose := cat(1,parent[1:3]+(offset+parent[4]*turn+cross(parent[5:7],turn)),
      Quat.product(parent[4:7],localRotation));
  end childPose;
  annotation(Documentation(info="<html>
<p>Compute <a href=\"modelica://Rumoca.MultiBodyLie.KinematicBranches.depths\">depths</a>
and <a href=\"modelica://Rumoca.MultiBodyLie.KinematicBranches.leaves\">leaves</a> from
the same parent array. Then give
<a href=\"modelica://Rumoca.MultiBodyLie.KinematicBranches.paths\">paths</a> one row per
leaf and enough columns for the longest root-to-leaf path. Ignore zero padding when
indexing bodies.</p>
<p>A shared ancestor occurs in multiple rows. Use
<a href=\"modelica://Rumoca.MultiBodyLie.KinematicBranches.owners\">owners</a> when a
body should be processed by a single branch.</p>
</html>"));
end KinematicBranches;
