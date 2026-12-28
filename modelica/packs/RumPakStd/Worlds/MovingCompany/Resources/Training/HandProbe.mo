// SPDX-License-Identifier: Apache-2.0
within ;
package HandProbe "Isolated contact and virtual work checks on the imported P1 hand links"
  import C = Rumoca.Collision;
  import G = RumPakStd.Worlds.MovingCompany.CartonGeometry;
  import L = RumPakStd.Worlds.MovingCompany.Layout;
  import Links = Rumoca.Simulation.Robotics.LinkContact;
  import Tree = Rumoca.MultiBodyLie.Math;
  import Q = Rumoca.LieGroups.SO3.Quat;
  import P1 = AgibotA3UltraP1.Data;

  function pose "Move along a fixed velocity in independent coordinates"
    input P1 rig;
    input Real q[rig.joints+7],v[rig.joints+6],dt;
    output Real p[rig.bodies,3],R[rig.bodies,3,3];
  protected
    Real angle[rig.bodies-1],turns[rig.bodies-1,3,3];
    Integer k;
  algorithm
    for i in 1:rig.bodies-1 loop
      k:=rig.coordinate[i+6];
      angle[i]:=rig.angleOffset[i]+rig.multiplier[i+6]*(q[k+1]+dt*v[k]);
      turns[i,:,:]:=Tree.axisRotation(rig.axis[i,:],angle[i]);
    end for;
    (p,R):=Tree.revoluteTreePose(rig.parent,rig.offset,rig.mount,rig.axis,angle,
      q[1:3]+dt*v[1:3],Q.to_DCM(Q.normalize(q[4:7]))*Q.to_DCM(Q.exp_map(dt*v[4:6])),turns);
  end pose;

  function press "Register one finger against the top lip and resolve both wrenches"
    input Real p[3],R[3,3],r[3],T[3,3],dimension[3],side,indent;
    output Real load[6],normalLoad,imbalance;
  protected
    Real rows[G.count,6],basis[3,3],U[3,3],box[3],local[3],f[2,3],m[2,3],calls;
    Real angles[2,9],frames[G.count+1,3,3];
  algorithm
    rows:=G.shapes(L.cartonSize);
    for i in 1:G.count loop
      frames[i,:,:]:=G.axes;
    end for;
    frames[G.count+1,:,:]:=T;
    U:=R*transpose(T);
    basis[:,1]:=-U[:,2];
    basis[:,2]:=U[:,1];
    basis[:,3]:=U[:,3];
    local:={0,side*(L.cartonSize[2]-L.handhold[4])/2,
      L.cartonSize[3]/2-L.handhold[3]+L.handhold[2]/2-dimension[1]+indent};
    box:=p+R*r-basis*local;
    angles[1,:]:=cat(1,basis[:,1],basis[:,2],basis[:,3]);
    angles[2,:]:=cat(1,R[:,1],R[:,2],R[:,3]);
    (f,m,calls):=C.worldWrenches({box,p},angles,zeros(2,3),zeros(2,3),
      cat(1,G.kind,{C.ShapeKind.Capsule}),cat(1,fill(1,G.count),{2}),
      cat(1,rows[:,1:3],{r}),frames,
      cat(1,rows[:,4:6],{dimension}),fill(1,G.count+1),cat(1,G.group,{4}),
      fill(C.ShapeKind.Plane,0),zeros(0,3),zeros(0,3,3),zeros(0,3),fill(1,0),fill(1,0),
      {1e5},{12.},{.8},{.0001},{.01},G.mask,fill(true,2,2));
    load:=cat(1,f[2,:],m[2,:]);
    normalLoad:=f[1,:]*basis[:,3];
    imbalance:=max(max(abs(f[1,:]+f[2,:])),max(abs(m[1,:]+m[2,:]+cross(box-p,f[1,:]))));
  end press;

  function check "Hold each measured wrench fixed for a central difference of virtual work"
    input P1 rig;
    input Real h;
    output Real errors[5] "Loaded cases, maximum clearance force, wrench imbalance, work error, minimum lip load";
  protected
    Real p[rig.bodies,3],R[rig.bodies,3,3],u[rig.bodies,3],U[rig.bodies,3,3];
    Real w[rig.bodies,3],W[rig.bodies,3,3],axis[rig.bodies-1,3];
    Real v[rig.joints+6],q[rig.joints+7],effort[rig.joints+6];
    Real load[6],spin[3],difference[3,3],normal,imbalance,work;
    Integer b;
  algorithm
    q:=rig.initialPosition;
    q[4:7]:=Q.exp_map({.4,-.3,.7});
    v:={.3*cos(i) for i in 1:rig.joints+6};
    (p,R):=pose(rig,q,v,0);
    (u,U):=pose(rig,q,v,h);
    (w,W):=pose(rig,q,v,-h);
    axis:={R[i+1,:,:]*rig.axis[i,:] for i in 1:rig.bodies-1};
    errors:={0,0,0,0,1e6};
    for i in 1:rig.shellCount loop
      if not rig.shellBox[i] then
        b:=rig.shellBody[i];
        for side in -1:2:1 loop
          (load,normal,imbalance):=press(p[b,:],R[b,:,:],rig.shellR[i,:],rig.shellT[i,:,:],
            rig.shellSize[i,:],side,-.002);
          errors[2]:=max(errors[2],max(abs(load)));
          (load,normal,imbalance):=press(p[b,:],R[b,:,:],rig.shellR[i,:],rig.shellT[i,:,:],
            rig.shellSize[i,:],side,.0001);
          effort:=Links.effort(rig.joints+6,{b},rig.parent,p,R[1,:,:],axis,rig.coordinate,rig.multiplier,{load});
          difference:=((U[b,:,:]-W[b,:,:])/(2*h))*transpose(R[b,:,:]);
          spin:={difference[3,2],difference[1,3],difference[2,1]};
          work:=load[1:3]*((u[b,:]-w[b,:])/(2*h))+load[4:6]*spin;
          errors[1]:=errors[1]+1;
          errors[3]:=max(errors[3],imbalance);
          errors[4]:=max(errors[4],abs(effort*v-work));
          errors[5]:=min(errors[5],normal);
        end for;
      end if;
    end for;
    assert(errors[1]==36 and errors[5]>1,"Expected both slot rims to support all 18 finger capsules");
    assert(max(errors[2:4])<1e-6,"Unexpected free contact, imbalance or virtual-work discrepancy");
  end check;

  model LinkPower "Compare the 24 hand frames against point Jacobians over a family of poses"
    parameter P1 rig;
    Real errors[3];
  equation
    errors=Rumoca.Tests.LinkContactTests.check(rig.joints+6,rig.shellBody,rig.parent,rig.coordinate,
      rig.multiplier,rig.offset,rig.mount,rig.axis,time);
  end LinkPower;

  model Connected "Open-loop assembly for the initial step test"
    extends RumPakStd.Worlds.MovingCompany.AgibotHandling(rig=P1());
  end Connected;

  model Cases
    parameter P1 rig;
    Real errors[5];
  equation
    errors=check(rig,1e-5*(1+time));
  end Cases;
end HandProbe;
