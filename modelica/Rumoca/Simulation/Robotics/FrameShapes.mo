within Rumoca.Simulation.Robotics;
partial model FrameShapes "Body-local collision geometry, one owner per shape"
  import ShapeKind=Rumoca.Collision.ShapeKind;
  parameter Integer nBodies(min=0)=0;
  parameter Integer entity[nBodies](each min=0)={i for i in 1:nBodies} "Entity owning each frame";
  parameter Integer link[nBodies](each min=0)=fill(0,nBodies) "Link within the entity, zero for its root";
  parameter Motion motion[nBodies]=fill(Motion.Dynamic,nBodies) "Moving owners, including prescribed frames";
  parameter Integer nShapes(min=0)=0;
  parameter ShapeKind kind[nShapes]=fill(ShapeKind.Sphere,nShapes);
  parameter Integer owner[nShapes](each min=1,each max=nBodies)=fill(1,nShapes) "Body frame index for each shape";
  parameter Real r[nShapes,3](each unit="m")=zeros(nShapes,3) "Shape origins in their owner's frame";
  parameter Real T[nShapes,3,3]={identity(3) for i in 1:nShapes} "Rotation from owner frame to shape frame";
  parameter Real size[nShapes,3](each unit="m",each min=0)=zeros(nShapes,3);
  parameter Integer material[nShapes](each min=1)=ones(nShapes);
  parameter Integer group[nShapes](each min=1)=ones(nShapes);
  parameter Boolean bodyPairs[:,:]=fill(true,0,0) "Optional symmetric body-pair mask. Empty allows all distinct owners";
end FrameShapes;
