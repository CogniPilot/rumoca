// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.MultiBodyLie;
package HingeSensitivity "First variation of one constrained floating-base step"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import dot4 = Rumoca.LinearAlgebra.FusedProducts.dot4;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import cross3 = Rumoca.LinearAlgebra.FusedProducts.vectorProduct;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function quaternionLength "Smooth normalization on the domain checked by the forward step"
    input Real q[4];
    output Real length;
  algorithm
    length := sqrt(dot4(q,q));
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

  // The two tangent projections follow NablaEngine forest_engine/adjoint.py,
  // Copyright 2026 The NablaEngine Authors, Apache-2.0.
  // https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine/adjoint.py
  function turnPullback "Fused tangent projection for the free-joint update"
    input Real q[4], omega[3], h, seed[4];
    output Real result[7] "Quaternion and angular-rate cotangents";
  protected
    Real half, theta, squared, norm, length, along, sinc, radial, scale;
    Real u[4], dq[4], next[4], bar[4], poseBar[4], increment[4];
  algorithm
    half := 0.5*h;
    theta := half*sqrt(dot3(omega,omega));
    squared := theta*theta;
    if squared < 1e-4 then
      sinc := 1-squared/6;
      radial := -1/3+squared/30;
    else
      sinc := sin(theta)/theta;
      radial := fma(theta,cos(theta),-sin(theta))/(squared*theta);
    end if;
    norm := quaternionLength(q);
    u := q/norm;
    dq := cat(1,{cos(theta)},(half*sinc)*omega);
    next := K.product(u,dq);
    // Accumulate from the scalar product before subtracting vector terms.
    next[1] := fma(-u[4],dq[4],fma(-u[3],dq[3],fma(-u[2],dq[2],u[1]*dq[1])));
    length := quaternionLength(next);
    next := next/length;
    along := fma(next[4],seed[4],fma(next[3],seed[3],fma(next[2],seed[2],next[1]*seed[1])));
    for k in 1:4 loop
      bar[k] := fma(-next[k],along,seed[k])/length;
    end for;
    poseBar := K.product(bar,cat(1,{dq[1]},-dq[2:4]),true);
    poseBar[3] := fma(-bar[4],dq[2],fma(bar[3],dq[1],fma(bar[2],dq[4],-bar[1]*dq[3])));
    increment := K.product(cat(1,{u[1]},-u[2:4]),bar);
    along := dot4(u,poseBar);
    for k in 1:4 loop
      result[k] := fma(-u[k],along,poseBar[k])/norm;
    end for;
    scale := half*half*fma(half*dot3(omega,increment[2:4]),radial,-increment[1]*sinc);
    for k in 1:3 loop
      result[4+k] := fma(half*sinc,increment[1+k],scale*omega[k]);
    end for;
    annotation(Documentation(info="<html><p>At each normalization the cotangent is
projected onto the tangent space of the unit quaternion. The radial derivative
of sinc has a removable singularity at rest. Applying the projections
before accumulating rates limits cancellation on loaded joints.</p></html>"));
  end turnPullback;

  function freeTwist "Body angular and world linear components at the root origin"
    input Real generalized[6], rotation[4];
    output Real twist[6];
  algorithm
    twist := cat(1,K.rotate(rotation,generalized[4:6]),generalized[1:3]);
  end freeTwist;

  function root "Kinetic state and three virtual motions at a floating root"
    input Real pose[7] "Position and normalized orientation from forward kinematics";
    input Real rate[6], gravity[3];
    input Real directions[4,6] "Acceleration, multiplier, damped multiplier and acceleration difference";
    output Real state[34] "Pose, angular velocity, acceleration, lambda, y and acceleration difference";
  protected
    Real q[4], velocity[6], acceleration[6];
  algorithm
    q := pose[4:7];
    velocity := freeTwist(rate,q);
    acceleration := freeTwist(directions[1,:],q);
    state := cat(1,pose[1:3],q,velocity[1:3],acceleration[1:3],acceleration[4:6]-gravity,
      freeTwist(directions[2,:],q),freeTwist(directions[3,:],q),freeTwist(directions[4,:],q));
  end root;

  function transport "Move a virtual motion between adjacent body origins"
    input Real upstream[6], arm[3], axis[3], speed;
    output Real motion[6];
  algorithm
    for k in 1:3 loop
      motion[k] := fma(axis[k],speed,upstream[k]);
    end for;
    motion[4:6] := upstream[4:6]+cross3(upstream[1:3],arm);
  end transport;

  function descend "Propagate actual acceleration and three virtual velocities to one child"
    input Real parent[34], joint[14];
    input Real components[5] "Acceleration, multiplier, rate, damped multiplier and acceleration difference";
    output Real state[34];
  protected
    Real placed[10], axis[3], arm[3], omega[3], relative[3], acceleration[6], rotation[6];
  algorithm
    placed := H.place(parent[1:7],joint);
    axis := placed[8:10];
    arm := placed[1:3]-parent[1:3];
    omega := parent[8:10];
    relative := axis*components[3];
    rotation := transport(parent[11:16],arm,axis,components[1]);
    acceleration := cat(1,rotation[1:3]+cross3(omega,relative),
      rotation[4:6]+cross3(omega,cross3(omega,arm)));
    state := cat(1,placed[1:7],omega+relative,acceleration,
      transport(parent[17:22],arm,axis,components[2]),
      transport(parent[23:28],arm,axis,components[4]),
      transport(parent[29:34],arm,axis,components[5]));
  end descend;

  function work "Two local Newton-Euler wrenches paired with the virtual motions"
    input Real state[34], body[11];
    output Real value[1];
  protected
    Real actual[6], difference[6], c[3], frame[4];
  algorithm
    c := K.rotate(state[4:7],body[2:4]);
    frame := K.product(state[4:7],body[8:11]);
    actual := H.wrench(c,frame,body[5:7],body[1],state[8:16]);
    difference := H.wrench(c,frame,body[5:7],body[1],cat(1,zeros(3),state[29:34]));
    value[1] := dot3(state[26:28],difference[1:3])+dot3(state[23:25],difference[4:6])
      -dot3(state[20:22],actual[1:3])-dot3(state[17:19],actual[4:6]);
    annotation(Documentation(info="<html><p>For M the mass, b the bias, C the damping,
a the constrained acceleration, z the advanced acceleration and h the step,
solve (M + h C) y = bar(z) and H lambda = M y for the active Hessian H.
Differentiate y' M (a - z) - lambda' (M a + b) at fixed a, z, y, lambda.
Evaluating each pairing at the body origin avoids subtracting moments about
a distant point. Armature and damping are configuration independent. Forces
and contacts contribute separately. The Newton iteration count is frozen.</p></html>"));
  end work;

  function contactContribution "Accumulate one support column at the actual point, in dof order"
    input Real partialVelocity[18], axis[3], anchor[3], point[3], components[3], signFactor;
    output Real velocity[18];
  protected
    Real column[3], signed[3];
  algorithm
    column := cross3(axis,point-anchor);
    signed := signFactor*components;
    for k in 1:3 loop
      for i in 1:3 loop
        velocity[3*k-3+i] := fma(signed[k],column[i],partialVelocity[3*k-3+i]);
        velocity[3*k+6+i] := fma(signed[k],axis[i],partialVelocity[3*k+6+i]);
      end for;
    end for;
  end contactContribution;

  function resolve "Three components in a flattened row-major contact frame"
    input Real value[3], axes[9];
    output Real components[3];
  algorithm
    components := {dot3(axes[1:3],value),dot3(axes[4:6],value),dot3(axes[7:9],value)};
  end resolve;

  function localFrame "Resolve virtual point velocities along the contact frame"
    input Real velocity[9], axes[9];
    output Real motion[9];
  algorithm
    motion := cat(1,resolve(velocity[1:3],axes),resolve(velocity[4:6],axes),resolve(velocity[7:9],axes));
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

  // Contact response and its derivative adapted from NablaEngine
  // forest_engine/adjoint_contact.py, Copyright 2026 The NablaEngine Authors (Apache-2.0).
  // https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine/adjoint_contact.py
  function impedanceSlope "Stable signed derivative inside the impedance transition"
    import P = Rumoca.MultiBodyLie.PyramidBlocks;
    input Real solimp[5], gap;
    output Real slope;
  protected
    Real low, high, mid, power, width, x, y, halfWidth, raw, magnitude;
  algorithm
    low := min(max(solimp[1],1e-4),0.9999);
    high := min(max(solimp[2],1e-4),0.9999);
    width := max(solimp[3],1e-15);
    mid := min(max(solimp[4],1e-4),0.9999);
    power := max(solimp[5],1);
    x := abs(gap)/width;
    magnitude := 0;
    if low <> high and solimp[3]>1e-15 and x>0 and x<1 then
      // Subtract in length units before dividing near the upper plateau.
      y := if x<=mid then x else (width-abs(gap))/width;
      halfWidth := if x<=mid then mid else 1-mid;
      raw := P.rawImpedance(x,power,mid,low,high);
      if power==1 then
        magnitude := high-low;
      elseif raw>=low and raw<=high then
        magnitude := power*P.impedancePower(y,power-1)/P.impedancePower(halfWidth,power-1)*(high-low);
      end if;
    end if;
    slope := (if gap<0 then -magnitude else magnitude)/width;
  end impedanceSlope;

  function contactLoad "Cotangents of local acceleration, multiplier, velocity and signed gap"
    import P = Rumoca.MultiBodyLie.PyramidBlocks;
    import project = Rumoca.MultiBodyLie.PyramidSteps.project;
    input Real motion[9], gap, inverseWeight, mu, residual[4];
    input Boolean four, limit;
    input Real solref[2], solimp[5], step;
    output Real result[11];
  protected
    Real a[4], l[4], v[4], da[4], dl[4], k, b, imp, slope, reg, w, dw, g, dg, x, db, friction;
  algorithm
    (k,b,imp) := P.impedanceBase(solref,solimp,gap,step);
    slope := impedanceSlope(solimp,gap);
    reg := inverseWeight*(1-imp)/imp;
    w := 1/max(1e-15,reg);
    dw := if reg>1e-15 then slope/(inverseWeight*(1-imp)*(1-imp)) else 0;
    g := k*imp*gap;
    dg := k*fma(slope,gap,imp);
    friction := if four then mu else 0;
    a := project(cat(1,motion[1:3],{friction}));
    l := project(cat(1,motion[4:6],{friction}));
    v := project(cat(1,motion[7:9],{friction}));
    db := 0;
    for j in 1:4 loop
      x := fma(b,v[j],a[j]+g);
      if (four or j==1) and residual[j]<0 then
        da[j] := -w*l[j];
        dl[j] := -w*x;
        // The scalar limit rounds dD*x before the multiply-add. Contact
        // faces share the rounded D*dg across the pyramid.
        db := fma(-l[j],if limit then fma(w,dg,dw*x) else fma(dw,x,w*dg),db);
      else
        da[j] := 0;
        dl[j] := 0;
      end if;
    end for;
    result[1:3] := {da[1]+da[2]+da[3]+da[4],fma(-friction,da[2],friction*da[1]),fma(-friction,da[4],friction*da[3])};
    result[4:6] := {dl[1]+dl[2]+dl[3]+dl[4],fma(-friction,dl[2],friction*dl[1]),fma(-friction,dl[4],friction*dl[3])};
    result[7:9] := b*result[1:3];
    if limit and residual[1]<0 then
      result[7] := -w*b*l[1];
    end if;
    result[10] := db;
    result[11] := b;
    annotation(Documentation(info="<html><p>This is the negative derivative of the active
quadratic response at fixed acceleration and multiplier, equivalently the
pullback of contactWork with a unit seed. Velocity gradients share a single
damping factor. Inactive faces contribute zero including at ties.</p></html>"));
  end contactLoad;

  function worldLoad "Dual motion at a witness in world axes, followed by its point gradient"
    input Real frame[9], load[11], velocity[18];
    output Real value[21] "Acceleration, multiplier, velocity, point and frame covectors";
  protected
    Real damped[3];
  algorithm
    for i in 1:3 loop
      value[i] := dot3(load[1:3],{frame[i],frame[3+i],frame[6+i]});
      value[i+3] := dot3(load[4:6],{frame[i],frame[3+i],frame[6+i]});
      value[i+6] := load[11]*value[i];
      damped[i] := fma(load[11],velocity[i+6],velocity[i]);
    end for;
    value[10:12] := cross3(value[7:9],velocity[16:18])+cross3(value[1:3],velocity[10:12])
      +cross3(value[4:6],velocity[13:15]);
    for j in 1:3 loop
      for k in 1:3 loop
        value[9+3*j+k] := fma(load[j+3],velocity[k+3],load[j]*damped[k]);
      end for;
    end for;
  end worldLoad;

  function columnLoad "Pull a witness covector back along one rotational support column"
    input Real axis[3], anchor[3], point[3], components[3], response[9], signFactor;
    output Real load[7] "Force, torque and rate gradient";
  protected
    Real g[3], r[3], weights[3];
  algorithm
    weights := signFactor*components;
    r := point-anchor;
    for i in 1:3 loop
      g[i] := fma(weights[2],response[3+i],fma(weights[3],response[6+i],weights[1]*response[i]));
    end for;
    load[1:3] := cross3(axis,g);
    load[4:6] := cross3(axis,cross3(r,g));
    load[7] := signFactor*dot3(cross3(axis,r),response[7:9]);
  end columnLoad;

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
  annotation(Documentation(info="<html>
<p>For a floating tree with hinges,
<a href=\"modelica://Rumoca.MultiBodyLie.HingeSensitivity.work\">work</a> pairs local
Newton–Euler forces and moments with virtual motions. To propagate a scalar objective
through that calculation, see
<a href=\"modelica://Rumoca.MultiBodyLie.HingeLoads.bodyWork\">bodyWork</a>. For just
the differential of a pose update, see
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity\">FloatingStepSensitivity</a>.</p>
</html>"));
end HingeSensitivity;
