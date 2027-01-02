// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
package MicroDuckLayout "Packed inertia and joint indexing in the prepared MicroDuck replay"
  constant Integer warpIterations = 24 "Constraint iterations in the Warp fixture";
  constant Integer warpLineIterations = 56 "Line search iterations in the Warp fixture";

  constant Integer rowStart[22] = {
    1, 22, 43, 64, 85, 106, 127, 138, 149, 160, 171, 182, 193, 204, 215,
    226, 237, 248, 259, 270, 281, 292};
  constant Integer massEntry[291] = {
    1, 2, 4, 7, 11, 16, 22, 29, 37, 46, 56, 67, 74, 82, 91,
    101, 112, 119, 127, 136, 146, 2, 3, 5, 8, 12, 17, 23, 30, 38,
    47, 57, 68, 75, 83, 92, 102, 113, 120, 128, 137, 147, 4, 5, 6,
    9, 13, 18, 24, 31, 39, 48, 58, 69, 76, 84, 93, 103, 114, 121,
    129, 138, 148, 7, 8, 9, 10, 14, 19, 25, 32, 40, 49, 59, 70,
    77, 85, 94, 104, 115, 122, 130, 139, 149, 11, 12, 13, 14, 15, 20,
    26, 33, 41, 50, 60, 71, 78, 86, 95, 105, 116, 123, 131, 140, 150,
    16, 17, 18, 19, 20, 21, 27, 34, 42, 51, 61, 72, 79, 87, 96,
    106, 117, 124, 132, 141, 151, 22, 23, 24, 25, 26, 27, 28, 35, 43,
    52, 62, 29, 30, 31, 32, 33, 34, 35, 36, 44, 53, 63, 37, 38,
    39, 40, 41, 42, 43, 44, 45, 54, 64, 46, 47, 48, 49, 50, 51,
    52, 53, 54, 55, 65, 56, 57, 58, 59, 60, 61, 62, 63, 64, 65,
    66, 67, 68, 69, 70, 71, 72, 73, 80, 88, 97, 107, 74, 75, 76,
    77, 78, 79, 80, 81, 89, 98, 108, 82, 83, 84, 85, 86, 87, 88,
    89, 90, 99, 109, 91, 92, 93, 94, 95, 96, 97, 98, 99, 100, 110,
    101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 114, 115,
    116, 117, 118, 125, 133, 142, 152, 119, 120, 121, 122, 123, 124, 125, 126,
    134, 143, 153, 127, 128, 129, 130, 131, 132, 133, 134, 135, 144, 154, 136,
    137, 138, 139, 140, 141, 142, 143, 144, 145, 155, 146, 147, 148, 149, 150,
    151, 152, 153, 154, 155, 156};
  constant Integer columns[291] = {
    1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
    16, 17, 18, 19, 20, 21, 1, 2, 3, 4, 5, 6, 7, 8, 9,
    10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 1, 2, 3,
    4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18,
    19, 20, 21, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12,
    13, 14, 15, 16, 17, 18, 19, 20, 21, 1, 2, 3, 4, 5, 6,
    7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21,
    1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
    16, 17, 18, 19, 20, 21, 1, 2, 3, 4, 5, 6, 7, 8, 9,
    10, 11, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 1, 2,
    3, 4, 5, 6, 7, 8, 9, 10, 11, 1, 2, 3, 4, 5, 6,
    7, 8, 9, 10, 11, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10,
    11, 1, 2, 3, 4, 5, 6, 12, 13, 14, 15, 16, 1, 2, 3,
    4, 5, 6, 12, 13, 14, 15, 16, 1, 2, 3, 4, 5, 6, 12,
    13, 14, 15, 16, 1, 2, 3, 4, 5, 6, 12, 13, 14, 15, 16,
    1, 2, 3, 4, 5, 6, 12, 13, 14, 15, 16, 1, 2, 3, 4,
    5, 6, 17, 18, 19, 20, 21, 1, 2, 3, 4, 5, 6, 17, 18,
    19, 20, 21, 1, 2, 3, 4, 5, 6, 17, 18, 19, 20, 21, 1,
    2, 3, 4, 5, 6, 17, 18, 19, 20, 21, 1, 2, 3, 4, 5,
    6, 17, 18, 19, 20, 21};
  constant Integer warpRowOffset[size(rowStart, 1)] =
    {rowStart[row] - 1 for row in 1:size(rowStart, 1)}
    "Zero-based offsets for the Warp gather";
  constant Integer warpGather[size(massEntry, 1)] =
    {(massEntry[term] - 1)*Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic.massIndexRadix
      + columns[term] - 1 for term in 1:size(massEntry, 1)}
    "Warp words with zero-based mass address in the high word and coordinate in the low word";
  constant Integer massRow[156] = {
    1, 2, 2, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 5,
    6, 6, 6, 6, 6, 6, 7, 7, 7, 7, 7, 7, 7, 8, 8,
    8, 8, 8, 8, 8, 8, 9, 9, 9, 9, 9, 9, 9, 9, 9,
    10, 10, 10, 10, 10, 10, 10, 10, 10, 10, 11, 11, 11, 11, 11,
    11, 11, 11, 11, 11, 11, 12, 12, 12, 12, 12, 12, 12, 13, 13,
    13, 13, 13, 13, 13, 13, 14, 14, 14, 14, 14, 14, 14, 14, 14,
    15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 16, 16, 16, 16, 16,
    16, 16, 16, 16, 16, 16, 17, 17, 17, 17, 17, 17, 17, 18, 18,
    18, 18, 18, 18, 18, 18, 19, 19, 19, 19, 19, 19, 19, 19, 19,
    20, 20, 20, 20, 20, 20, 20, 20, 20, 20, 21, 21, 21, 21, 21,
    21, 21, 21, 21, 21, 21};
  constant Integer massColumn[156] = {
    1, 1, 2, 1, 2, 3, 1, 2, 3, 4, 1, 2, 3, 4, 5,
    1, 2, 3, 4, 5, 6, 1, 2, 3, 4, 5, 6, 7, 1, 2,
    3, 4, 5, 6, 7, 8, 1, 2, 3, 4, 5, 6, 7, 8, 9,
    1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 1, 2, 3, 4, 5,
    6, 7, 8, 9, 10, 11, 1, 2, 3, 4, 5, 6, 12, 1, 2,
    3, 4, 5, 6, 12, 13, 1, 2, 3, 4, 5, 6, 12, 13, 14,
    1, 2, 3, 4, 5, 6, 12, 13, 14, 15, 1, 2, 3, 4, 5,
    6, 12, 13, 14, 15, 16, 1, 2, 3, 4, 5, 6, 17, 1, 2,
    3, 4, 5, 6, 17, 18, 1, 2, 3, 4, 5, 6, 17, 18, 19,
    1, 2, 3, 4, 5, 6, 17, 18, 19, 20, 1, 2, 3, 4, 5,
    6, 17, 18, 19, 20, 21};
  constant Integer diagonal[21] = {
    1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 66, 73, 81, 90, 100,
    111, 118, 126, 135, 145, 156};
  constant Integer jointType[16] = {0, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3};
  constant Integer positionStart[16] = {1, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22};
  constant Integer velocityStart[16] = {1, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21};
  constant Integer bodyParent[17] = {1, 1, 2, 3, 4, 5, 6, 2, 8, 9, 10, 11, 2, 13, 14, 15, 16};
  constant Integer bodyFirstJoint[17] = {1, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16};
  constant Integer bodyJointCount[17] = cat(1, {0}, fill(1, 16));
  constant Integer bodyFirstAxis[17] = cat(1, {1}, velocityStart);
  constant Integer bodyAxisCount[17] = {0, 6, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1};
  constant Integer subtreeSize[17] = {17, 16, 5, 4, 3, 2, 1, 5, 4, 3, 2, 1, 5, 4, 3, 2, 1};
  constant Integer bodyRoot[17] = cat(1, {1}, fill(2, 16));
  constant Integer jointBody[16] = 2:17;
  constant Integer axisBody[21] = {2, 2, 2, 2, 2, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17};
  constant Boolean bodyAffects[17, 21] =
    Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.ancestorAxes(bodyParent, axisBody);
  constant Integer packedStart[22] = cat(1, {1}, diagonal + fill(1, 21));
  annotation(Documentation(info="<html>
<p>The replay has 22 positions and 21 velocities. The first scalar joint starts at
position 8 and velocity 7 because the floating root stores a quaternion. Use
<code>positionStart</code> and <code>velocityStart</code> for those one-based offsets.</p>
<p>The Warp gather uses zero-based row offsets. For locating a physical inertia entry in
the Newton matrix, see
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckWalkingHessian.inertiaEntry\">inertiaEntry</a>.</p>
</html>"));
end MicroDuckLayout;
