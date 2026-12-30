// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model ViewportVertex "Project a Render system pose and mesh vertex into WebGPU clip coordinates"
  input Real vertexX, vertexY, vertexZ "Position in glTF or ENU axes";
  input Real normalX, normalY, normalZ;
  input Real red, green, blue "Mesh colour in linear light";
  input Real nodeX, nodeY, nodeZ, nodeW, nodeI, nodeJ, nodeK "glTF local pose, scalar-first quaternion";
  input Real parentX, parentY, parentZ, parentW, parentI, parentJ, parentK "glTF parent pose";
  input Real modelX, modelY, modelZ, modelW, modelI, modelJ, modelK "ECS world pose in ENU";
  input Real followX, followY, followZ, followW, followI, followJ, followK "ECS camera target pose";
  input Real assetScale "Uniform model scale";
  input Real useGltf "One for glTF geometry and zero for ENU";
  input Real azimuth, elevation, range, aspect "Orbit view";
  output Real clipX, clipY, clipZ, clipW "Homogeneous WebGPU clip position";
  output Real light "Diffuse and ambient light";
  output Real litRed, litGreen, litBlue "Linear colour interpolated across the triangle";
  output Real worldX, worldY, worldZ "Position in metres, east, north, up";
protected
  model Rotate "Component form of the scalar-first quaternion action"
    input Real w, i, j, k;
    input Real x, y, z;
    output Real a, b, c;
  protected
    Real dx, dy, dz;
  equation
    dx = 2*(j*z-k*y);
    dy = 2*(k*x-i*z);
    dz = 2*(i*y-j*x);
    a = x+w*dx+j*dz-k*dy;
    b = y+w*dy+k*dx-i*dz;
    c = z+w*dz+i*dy-j*dx;
  end Rotate;

  Rotate p0(w=nodeW,i=nodeI,j=nodeJ,k=nodeK,x=vertexX,y=vertexY,z=vertexZ);
  Rotate p1(w=parentW,i=parentI,j=parentJ,k=parentK,x=p0.a+nodeX,y=p0.b+nodeY,z=p0.c+nodeZ);
  Rotate n0(w=nodeW,i=nodeI,j=nodeJ,k=nodeK,x=normalX,y=normalY,z=normalZ);
  Rotate n1(w=parentW,i=parentI,j=parentJ,k=parentK,x=n0.a,y=n0.b,z=n0.c);
  Rotate p2(w=modelW,i=modelI,j=modelJ,k=modelK,
    x=(1-useGltf)*(p1.a+parentX)-useGltf*(p1.c+parentZ),
    y=(1-useGltf)*(p1.b+parentY)-useGltf*(p1.a+parentX),
    z=(1-useGltf)*(p1.c+parentZ)+useGltf*(p1.b+parentY));
  Rotate n2(w=modelW,i=modelI,j=modelJ,k=modelK,
    x=(1-useGltf)*n1.a-useGltf*n1.c,
    y=(1-useGltf)*n1.b-useGltf*n1.a,
    z=(1-useGltf)*n1.c+useGltf*n1.b);
  Rotate forward(w=followW,i=followI,j=followJ,k=followK,x=1,y=0,z=0);

  constant Real tanHalfFov=tan(55*(2*asin(1.0))/360);
  constant Real near=0.1;
  constant Real far=500.0;
  Real bearing, east, north, up, along, across;
equation
  worldX = modelX+assetScale*p2.a;
  worldY = modelY+assetScale*p2.b;
  worldZ = modelZ+assetScale*p2.c;
  bearing = azimuth+atan2(forward.b,forward.a);
  east = worldX-followX;
  north = worldY-followY;
  up = worldZ-followZ-1.15;
  along = cos(bearing)*east+sin(bearing)*north;
  across = cos(bearing)*north-sin(bearing)*east;
  clipX = across/(tanHalfFov*aspect);
  clipY = (cos(elevation)*up-sin(elevation)*along)/tanHalfFov;
  clipW = range-cos(elevation)*along-sin(elevation)*up;
  clipZ = far*(clipW-near)/(far-near);
  light = 0.50+0.50*max(0,0.36*n2.a-0.48*n2.b+0.8*n2.c);
  litRed = red*light;
  litGreen = green*light;
  litBlue = blue*light;
end ViewportVertex;
