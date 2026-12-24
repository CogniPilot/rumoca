// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model RayTriangle "Ray intersection and direct illumination for a double-sided triangle"
  input Real ox, oy, oz "Ray origin in ENU";
  input Real dx, dy, dz "Ray direction";
  input Real ax, ay, az "First triangle vertex";
  input Real bx, by, bz "Second triangle vertex";
  input Real cx, cy, cz "Third triangle vertex";
  input Real sunX, sunY, sunZ "Direction toward the sun";
  output Real distance "Positive hit distance, or a large sentinel";
  output Real diffuse "Directional Lambert factor at the hit";
  output Real weightB, weightC "Barycentric weights for interpolating triangle attributes";
protected
  Real ex, ey, ez, fx, fy, fz;
  Real px, py, pz, gx, gy, gz, qx, qy, qz;
  Real determinant, inverse, u, v, t;
  Real nx, ny, nz, length, face;
equation
  ex = bx-ax;
  ey = by-ay;
  ez = bz-az;
  fx = cx-ax;
  fy = cy-ay;
  fz = cz-az;
  px = dy*fz-dz*fy;
  py = dz*fx-dx*fz;
  pz = dx*fy-dy*fx;
  determinant = ex*px+ey*py+ez*pz;
  inverse = noEvent(if abs(determinant)>1e-7 then 1/determinant else 0);
  gx = ox-ax;
  gy = oy-ay;
  gz = oz-az;
  u = inverse*(gx*px+gy*py+gz*pz);
  qx = gy*ez-gz*ey;
  qy = gz*ex-gx*ez;
  qz = gx*ey-gy*ex;
  v = inverse*(dx*qx+dy*qy+dz*qz);
  weightB = u;
  weightC = v;
  t = inverse*(fx*qx+fy*qy+fz*qz);
  distance = noEvent(if t>1e-4 and u>=0 and v>=0 and u+v<=1 then t else 1e10);
  nx = ey*fz-ez*fy;
  ny = ez*fx-ex*fz;
  nz = ex*fy-ey*fx;
  length = sqrt(nx^2+ny^2+nz^2);
  face = noEvent(if determinant>=0 then 1 else -1);
  diffuse = max(0,face*(sunX*nx+sunY*ny+sunZ*nz)/max(1e-7,length));
end RayTriangle;
