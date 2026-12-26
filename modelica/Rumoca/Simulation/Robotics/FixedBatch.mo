within Rumoca.Simulation.Robotics;
model FixedBatch "Fixed world geometry with identities preserved across batches"
  extends ShapeBatch(n=0);
  parameter Integer entity[n](each min=0)=fill(0,n) "Zero denotes scenery without an entity";
  parameter Integer shape[n](each min=1)={i for i in 1:n} "Primitive within its owner";
end FixedBatch;
