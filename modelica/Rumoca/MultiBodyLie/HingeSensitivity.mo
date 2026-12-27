// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.MultiBodyLie;
package HingeSensitivity "First variation of one constrained floating-base step"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import dot3 = Rumoca.MultiBodyLie.RootFrame.dot3;
  import cross3 = Rumoca.MultiBodyLie.RootFrame.vectorProduct;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function quotient "Divide by the factor diagonal with one final rounding"
    input Real rhs, diagonal;
    output Real result[1];
  algorithm
    result := {rhs/diagonal};
  end quotient;

  function quaternionLength "Smooth normalization on the domain checked by the forward step"
    input Real q[4];
    output Real length;
  algorithm
    length := sqrt(fma(q[4],q[4],fma(q[3],q[3],fma(q[1],q[1],q[2]*q[2]))));
  end quaternionLength;

  function turn "Normalized quaternion update including the derivative at zero spin"
    input Real q[4], omega[3], h;
    output Real next[4];
  protected
    Real half, angle2, angle, increment[4];
  algorithm
    half := 0.5*h;
    angle2 := (half*half)*dot3(omega,omega);
    if angle2 < 1e-4 then
      // A polynomial in squared speed has a regular pullback at rest.
      // Dividing sin(angle) by speed loses the small radial derivative.
      increment := cat(1,{1-angle2*(0.5-angle2/24)},
        (half*(1-angle2*(1/6-angle2/120)))*omega);
    else
      angle := half*sqrt(dot3(omega,omega));
      increment := cat(1,{cos(angle)},(half*(sin(angle)/angle))*omega);
    end if;
    next := K.product(q/quaternionLength(q),increment,true);
    next := next/quaternionLength(next);
  end turn;

  function freeTwist "Body angular and world linear components at the root origin"
    input Real generalized[6], rotation[4];
    output Real twist[6];
  algorithm
    twist := cat(1,K.rotate(rotation,generalized[4:6]),generalized[1:3]);
  end freeTwist;

  function root "Pose, bias motion and five applications of the same motion basis"
    input Real pose[7], rate[6], gravity[3];
    input Real directions[4,6] "Acceleration, multiplier, damped multiplier and acceleration difference";
    output Real state[46];
  protected
    Real q[4], velocity[6];
  algorithm
    q := pose[4:7]/quaternionLength(pose[4:7]);
    velocity := freeTwist(rate,q);
    state := cat(1,pose[1:3],q,velocity[1:3],zeros(3),-gravity,
      freeTwist(directions[1,:],q),freeTwist(directions[2,:],q),velocity,
      freeTwist(directions[3,:],q),freeTwist(directions[4,:],q));
  end root;

  function descend "Propagate a joint and all virtual velocities to one child"
    input Real parent[46], origin[3], joint[14];
    input Real components[5] "Acceleration, multiplier, rate, damped multiplier and acceleration difference";
    output Real state[46];
  protected
    Real placed[10], axis[3], column[6], motion[9];
  algorithm
    placed := H.place(parent[1:7],joint);
    axis := placed[8:10];
    column := H.hinge(axis,origin,placed[1:3]);
    motion := H.descend(parent[8:16],parent[1:3],placed[1:3],axis,components[3]);
    state := cat(1,placed[1:7],motion,
      parent[17:22]+column*components[1],parent[23:28]+column*components[2],
      parent[29:34]+column*components[3],parent[35:40]+column*components[4],
      parent[41:46]+column*components[5]);
  end descend;

  function work "One body's contribution to the implicit residual paired with its adjoint"
    input Real state[46], origin[3], body[11];
    output Real value[1];
  protected
    Real spatial[16], pointVelocity[3], first[1], second[1];
  algorithm
    spatial := H.spatial(state[1:7],origin,state[8:16],body);
    pointVelocity := state[26:28]+cross3(state[23:25],state[1:3]-origin);
    first := H.mass(state[23:28],H.momentum(spatial[7:16],state[17:22]));
    second := H.mass(state[35:40],H.momentum(spatial[7:16],state[41:46]));
    value[1] := second[1]-first[1]-dot3(pointVelocity,spatial[1:3])-dot3(state[23:25],spatial[4:6]);
    annotation(Documentation(info="<html><p>For M the mass, b the bias, C the damping,
a the constrained acceleration, z the advanced acceleration and h the step,
solve (M + h C) y = bar(z) and H lambda = M y for the active Hessian H.
Differentiate y' M (a - z) - lambda' (M a + b) at fixed a, z, y, lambda.
The five spatial vectors let each body contribute independently. Armature
and damping are configuration independent. Forces and contacts contribute
separately. No derivative of the Newton iteration count is taken.</p></html>"));
  end work;

  function contactContribution "Accumulate one support column at the actual point, in dof order"
    input Real partialVelocity[9], axis[3], anchor[3], point[3], components[3], signFactor;
    output Real velocity[9];
  protected
    Real column[3], signed[3];
  algorithm
    column := cross3(axis,point-anchor);
    signed := signFactor*components;
    for k in 1:3 loop
      for i in 1:3 loop
        velocity[3*k-3+i] := fma(signed[k],column[i],partialVelocity[3*k-3+i]);
      end for;
    end for;
  end contactContribution;

  function localFrame "Resolve virtual point velocities along the contact frame"
    input Real velocity[9], axes[9];
    output Real motion[9];
  algorithm
    for k in 1:3 loop
      for i in 1:3 loop
        motion[3*k-3+i] := dot3(axes[3*i-2:3*i],velocity[3*k-2:3*k]);
      end for;
    end for;
  end localFrame;

  function projections "Apply the contact motion map to the three virtual velocities"
    input Real relative[18], origin[3], geometry[13];
    output Real motion[9];
  algorithm
    motion := cat(1,
      H.jacobian(relative[1:6],origin,geometry[1:3],geometry[4:12],1.0),
      H.jacobian(relative[7:12],origin,geometry[1:3],geometry[4:12],1.0),
      H.jacobian(relative[13:18],origin,geometry[1:3],geometry[4:12],1.0));
  end projections;

  function faceWork "Negative pairing of the constraint gradient and the implicit multiplier"
    input Real acceleration, multiplier, speed, terms[3], gap;
    input Boolean active, limit;
    output Real contribution;
  protected
    Real reference[2];
  algorithm
    reference := H.reference(terms,speed,gap);
    contribution := if active then -terms[3]*multiplier*
      (acceleration-(if limit then reference[1] else reference[2])) else 0.0;
  end faceWork;

  function contactWork "Sum only the faces selected by the accepted Newton solution"
    import P = Rumoca.MultiBodyLie.PyramidBlocks;
    import project = Rumoca.MultiBodyLie.PyramidSteps.project;
    input Real motion[9], gap, inverseWeight, mu;
    input Real residual[4] "Forward residuals fix the active set, including ties";
    input Boolean four, limit;
    input Real solref[2], solimp[5], step;
    output Real value[1];
  protected
    Real a[4], l[4], v[4], terms[3];
  algorithm
    (terms[1],terms[2],terms[3]) := P.positiveCoefficients(solref,solimp,gap,step,inverseWeight);
    if four then
      a := project(cat(1,motion[1:3],{mu}));
      l := project(cat(1,motion[4:6],{mu}));
      v := project(cat(1,motion[7:9],{mu}));
      value[1] := faceWork(a[1],l[1],v[1],terms,gap,residual[1]<0,false)
        +faceWork(a[2],l[2],v[2],terms,gap,residual[2]<0,false)
        +faceWork(a[3],l[3],v[3],terms,gap,residual[3]<0,false)
        +faceWork(a[4],l[4],v[4],terms,gap,residual[4]<0,false);
    else
      value[1] := faceWork(motion[1],motion[4],motion[7],terms,gap,residual[1]<0,limit);
    end if;
  end contactWork;

  function fractions "Hold the primal clamp pattern fixed during a contact differentiation"
    import M = Rumoca.MultiBodyLie.CapsuleManifold;
    input Real a[8], b[8];
    input Integer endpoint;
    output Real xy[2];
  protected
    Real da[3], db[3], diff[3], aa, ab, bb, det, x, y;
  algorithm
    da := a[4:6]*a[7];
    db := b[4:6]*b[7];
    diff := a[1:3]-b[1:3];
    aa := dot3(da,da);
    ab := -dot3(da,db);
    bb := dot3(db,db);
    det := fma(aa,bb,-ab*ab);
    (x,y) := M.closest(aa,ab,bb,-dot3(da,diff),dot3(db,diff),det,
      if abs(det)<1e-15 then endpoint+1 else 0);
    xy := {x,y};
  end fractions;

  function corePoints "Closest points, differentiated along the active shafts"
    input Real a[8], b[8], xy[2];
    input Boolean regularize;
    output Real centers[6];
  protected
    Real u[3], v[3], w[3], r[3], uu, uv, vv, det, x, y;
    Boolean freeA, freeB;
  algorithm
    u := a[4:6]*a[7];
    v := b[4:6]*b[7];
    r := a[1:3]-b[1:3];
    w := cross3(u,v);
    uu := dot3(u,u);
    uv := dot3(u,v);
    vv := dot3(v,v);
    det := dot3(w,w);
    freeA := abs(xy[1])<1 and uu>0;
    freeB := abs(xy[2])<1 and vv>0;
    x := xy[1];
    y := xy[2];
    if freeA and freeB then
      if det>0 and (not regularize or det>=1.2e-3*uu*vv) then
        x := dot3(cross3(v,r),w)/det;
        y := dot3(cross3(u,r),w)/det;
      end if;
    else
      if freeA then
        x := (uv*xy[2]-dot3(u,r))/uu;
      end if;
      if freeB then
        y := (uv*xy[1]+dot3(v,r))/vv;
      end if;
    end if;
    for k in 1:3 loop
      centers[k] := fma(x,u[k],a[k]);
      centers[k+3] := fma(y,v[k],b[k]);
    end for;
  end corePoints;

  function shaftNormal "Common perpendicular of two sliding shafts, oriented by the forward witness"
    input Real axisProduct[3], nominal[3];
    output Real normal[3];
  algorithm
    normal := (if dot3(axisProduct,nominal)<0 then -1.0 else 1.0)*
      axisProduct/sqrt(dot3(axisProduct,axisProduct));
  end shaftNormal;

  function separatedCores "Frame normal and signed core separation for a regular contact"
    input Real a[8], b[8], xy[2], nominal[3];
    input Real u[3], v[3], w[3], delta[3], length2;
    input Boolean sliding;
    output Real normal[3], distance;
  algorithm
    if sliding then
      // First-order contact jet. The closest fractions do not enter the
      // distance derivative. Differentiating the cross product avoids
      // cancellation when the two core points almost coincide.
      normal := shaftNormal(w,nominal);
      distance := dot3(nominal,b[1:3]+xy[2]*v-a[1:3]-xy[1]*u);
    else
      distance := sqrt(length2);
      normal := delta/distance;
    end if;
  end separatedCores;

  function pairWitness "Contact frame on the selected branch with a finite normal at coincidence"
    import M = Rumoca.MultiBodyLie.CapsuleManifold;
    input Real a[8], b[8], xy[2], nominal[3];
    input Boolean regularize "Use bounded derivatives for nearly parallel and coincident shafts";
    output Real witness[13];
  protected
    Real centers[6], delta[3], normal[3], frame[3,3], distance, gap, length2;
    Real u[3], v[3], w[3], area2, scale;
    Boolean sliding;
  algorithm
    centers := corePoints(a,b,xy,regularize);
    if a[7] == 0 then
      centers := cat(1,a[1:3],M.segmentPoint(a[1:3],b[1:3],b[4:6],b[7],regularize));
    end if;
    if b[7] == 0 then
      centers := cat(1,M.segmentPoint(b[1:3],a[1:3],a[4:6],a[7],regularize),b[1:3]);
    end if;
    delta := centers[4:6]-centers[1:3];
    length2 := dot3(delta,delta);
    u := a[4:6]*a[7];
    v := b[4:6]*b[7];
    w := cross3(u,v);
    area2 := dot3(w,w);
    scale := dot3(u,u)*dot3(v,v);
    sliding := abs(xy[1])<1 and abs(xy[2])<1 and area2>1e-12*scale and
      (not regularize or area2>=1.2e-3*scale);
    if length2 == 0 or (regularize and length2 < 1e-6) then
      normal := nominal;
      distance := dot3(delta,normal);
    else
      (normal,distance) := separatedCores(a,b,xy,nominal,u,v,w,delta,length2,sliding);
    end if;
    gap := distance-(a[8]+b[8]);
    frame := M.frame(normal);
    witness := cat(1,centers[1:3]+normal*fma(0.5,gap,a[8]),
      frame[1,:],frame[2,:],frame[3,:],{gap});
    annotation(Documentation(info="<html><p>With regularization enabled, follow NablaEngine's
forest contact adjoint (normal option 3) hold the normal fixed below
1 mm core separation. When both segment coordinates are free and the
squared sine between the shafts falls below 0.0012, hold those coordinates
fixed. This bounds the derivative at a nonunique closest pair.</p></html>"));
  end pairWitness;
end HingeSensitivity;
