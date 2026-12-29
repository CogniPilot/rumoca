// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
model WorldContacts "Apply one contact wrench per body or articulated link in a collision scene"
  import Rumoca.MultiBodyLie.{Forces,Interfaces,Types};
  extends FrameShapes(nBodies=1);
  outer Scene scene;
  Interfaces.Frame_a frames[nBodies];
  output Real force[nBodies,3](each unit="N");
  output Real torque[nBodies,3](each unit="N.m");
  output Real evaluatedPairs=contacts.evaluatedPairs;
protected
  Forces.WorldForceAndTorque wrench[nBodies](each resolveInFrame=Types.ResolveInFrameB.world,each animation=false);
  Rumoca.Simulation.Systems.RigidContacts contacts(
    nBodies=nBodies,entity=entity,link=link,motion=motion,nShapes=nShapes,kind=kind,owner=owner,
    r=r,T=T,size=size,material=material,group=group,bodyPairs=bodyPairs,
    nStatic=scene.nStatic,staticEntity=scene.staticEntity,staticShape=scene.staticShape,
    staticKind=scene.staticKind,staticR=scene.staticR,staticT=scene.staticT,staticSize=scene.staticSize,
    staticMaterial=scene.staticMaterial,staticGroup=scene.staticGroup,
    nMaterials=scene.nMaterials,nGroups=scene.nGroups,k=scene.k,d=scene.d,
    mu=scene.mu,eps=scene.eps,v_eps=scene.v_eps,collides=scene.collides);
equation
  for i in 1:nBodies loop
    connect(frames[i],wrench[i].frame_b);
    contacts.frames[i].position=frames[i].r_0;
    contacts.frames[i].rotation=transpose(frames[i].R.T);
    contacts.frames[i].velocity=transpose(frames[i].R.T)*frames[i].v;
    contacts.frames[i].spin=transpose(frames[i].R.T)*frames[i].R.w;
    force[i,:]=contacts.frames[i].wrench[1:3];
    torque[i,:]=contacts.frames[i].wrench[4:6];
    wrench[i].force=force[i,:];
    wrench[i].torque=torque[i,:];
  end for;
  annotation(Documentation(info="<html><p>Use one assembly with an <code>inner Simulation.Robotics.Scene</code> in the model containing the bodies. Connect each <code>frames[i]</code> to the frame that owns the corresponding body or articulated link. Each row of the shape table names its owner and its local placement. Shapes sharing a frame never collide. Use <code>bodyPairs</code> to exclude adjacent links and <code>scene.collides</code> to exclude group combinations.</p><p>Sphere bounds prune finite pairs. A plane projection prunes distant plane contacts. The scan uses fixed tables and is quadratic in the number of moving shapes. It evaluates the current pose and does not provide collision detection between integration steps. The existing primitive queries determine the supported pairs. An enabled unsupported pair is an error.</p></html>"));
end WorldContacts;
