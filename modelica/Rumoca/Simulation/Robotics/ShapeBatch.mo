within Rumoca.Simulation.Robotics;
partial model ShapeBatch "Collision primitives in one coordinate system"
  import Kind=Rumoca.Collision.ShapeKind;
  parameter Integer n(min=0) "Number of primitives";
  parameter Kind kind[n]=fill(Kind.Sphere,n);
  parameter Real r[n,3](each unit="m")=zeros(n,3) "Shape origins in the owning frame";
  parameter Real T[n,3,3]={identity(3) for i in 1:n} "Owner axes to shape axes";
  parameter Real size[n,3](each unit="m",each min=0)=zeros(n,3) "Dimensions by shape kind";
  parameter Integer material[n](each min=1)=fill(1,n);
  parameter Integer group[n](each min=1)=fill(1,n);
end ShapeBatch;
