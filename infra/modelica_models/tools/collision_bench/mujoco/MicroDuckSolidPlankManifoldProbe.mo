// SPDX-License-Identifier: Apache-2.0
model MicroDuckSolidPlankManifoldProbe "Independently query a packed finite plank and a pinned foot hull"
  import Convex = Rumoca.Collision.ConvexManifold;
  parameter Real board[8,3] = zeros(8,3);
  parameter Real foot[1343,3] = zeros(1343,3);
  parameter Integer boardOffsets[7] = fill(1,7);
  parameter Integer boardIndices[24] = fill(1,24);
  parameter Real boardNormals[6,3] = zeros(6,3);
  parameter Integer footOffsets[2433] = fill(1,2433);
  parameter Integer footIndices[7534] = fill(1,7534);
  parameter Real footNormals[2432,3] = zeros(2432,3);
  input Real origin[3] = {0,0,0};
  input Real rotation[3,3] = identity(3);
  discrete output Real gap(start=0,fixed=true);
  discrete output Real g[4](each start=0,each fixed=true) "Signed gap of each contact";
  discrete output Integer count(start=0,fixed=true);
  discrete output Real p[4,3](each start=0,each fixed=true);
  discrete output Real n[3](each start=0,each fixed=true);
  discrete output Boolean converged(start=true,fixed=true);
  function solve
    input Real board[:,3];
    input Real foot[:,3];
    input Integer boardOffsets[:];
    input Integer boardIndices[:];
    input Real boardNormals[size(boardOffsets,1)-1,3];
    input Integer footOffsets[:];
    input Integer footIndices[:];
    input Real footNormals[size(footOffsets,1)-1,3];
    input Real origin[3];
    input Real rotation[3,3];
    output Real gap;
    output Integer count;
    output Real p[4,3];
    output Real n[3];
    output Boolean converged;
    output Real g[4];
  protected
    Real center[3];
  algorithm
    center := sum(board[:,1]) / size(board,1) * {1,0,0} +
      sum(board[:,2]) / size(board,1) * {0,1,0} + sum(board[:,3]) / size(board,1) * {0,0,1};
    (p,n,gap,count,converged,g) := Convex.hullHull(board,boardOffsets,boardIndices,4,boardNormals,
      {origin+rotation*foot[i,:] for i in 1:size(foot,1)},footOffsets,footIndices,59,
      {rotation*footNormals[i,:] for i in 1:size(footNormals,1)},center-origin,1e-10,96);
  end solve;
equation
  when sample(0.005,0.005) then
    (gap,count,p,n,converged,g) = solve(board,foot,boardOffsets,boardIndices,boardNormals,footOffsets,footIndices,footNormals,origin,rotation);
  end when;
end MicroDuckSolidPlankManifoldProbe;
