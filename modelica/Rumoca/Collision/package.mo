within Rumoca;
package Collision "Rigid-shape queries and balanced contact wrenches"
  function normalConstraintForce "Solve a single frictionless, regularized contact constraint"
    input Real freeAcceleration(unit = "m/s2") "Relative normal acceleration without the contact";
    input Real referenceAcceleration(unit = "m/s2") "Requested relative normal acceleration";
    input Real inverseMass(unit = "1/kg") "Normal constraint-space inverse inertia";
    input Real regularization(unit = "1/kg") "Nonnegative diagonal regularization";
    output Real force(unit = "N") "Nonnegative normal contact force";
  algorithm
    assert(inverseMass >= 0 and regularization >= 0 and inverseMass + regularization > 0,
      "normalConstraintForce requires positive regularized inverse inertia");
    force := max(0, (referenceAcceleration - freeAcceleration) / (inverseMass + regularization));
    annotation(Documentation(info="<html>
<p>With free acceleration -2 m/s², reference acceleration zero, inverse mass 0.5 per kg
and zero regularization, the result is 4 N. Reversing the free acceleration gives zero
because the contact can push but cannot pull.</p>
<p>Minimizes the regularized quadratic acceleration objective over a single
nonnegative normal force. The caller supplies the contact reference acceleration
and regularization. See the frictionless case of
<a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#constraint-solver'>MuJoCo's constraint solver</a>.
Interacting contacts and friction require a coupled solve.</p>
</html>"));
  end normalConstraintForce;

  type ShapeKind = enumeration(
    Plane "Half-space below the plane through the shape origin with normal along the shape z axis",
    Sphere "Sphere about the shape origin; size = {radius, 0, 0}",
    Capsule "Segment along the shape x axis swept by a sphere; size = {radius, half length, 0}",
    Box "Box about the shape origin; size = half extents along the shape axes")
    "Closed set of collision shape kinds";

  constant Integer maxPoints[ShapeKind, ShapeKind] = {
    {0, 1, 2, 8},
    {1, 1, 1, 1},
    {2, 1, 2, 1},
    {8, 1, 1, 4}}
    "Largest number of contact points of each pair of kinds; 0 marks a pair that is not supported";

  record ContactPoint "One contact point between a shape a and a shape b; a pair function returns its points in a fixed order, so a point's position is its feature"
    Real gap(unit = "m") "Distance between the two surfaces along the normal; negative when they overlap";
    Real n[3] "Unit normal, resolved in the world frame, pointing from shape b towards shape a";
    Real armA[3](each unit = "m")
      "Witness point on shape a relative to the origin of the frame that owns a, resolved in the world frame";
    Real armB[3](each unit = "m")
      "Witness point on shape b relative to the origin of the frame that owns b, resolved in the world frame";
    annotation(Documentation(info="<html>
<p>The normal points from shape B toward shape A in world axes. Read <code>gap</code> in
metres along that normal. Negative values mean penetration. Each arm starts at its own
frame origin, so add the corresponding world origin before comparing witness
positions.</p>
</html>"));
  end ContactPoint;

  function planeSphere "Contact point of a sphere (shape a) with a plane fixed in the world (shape b): one point"
    input Real planePoint[3](each unit = "m") "A point of the plane, world frame";
    input Real planeNormal[3] "Unit normal of the plane, world frame, pointing out of the half-space";
    input Real origin[3](each unit = "m") "Origin of the frame that owns the sphere, world frame";
    input Real arm[3](each unit = "m") "Sphere centre relative to that origin, resolved in the world frame";
    input Real radius(unit = "m") "Sphere radius";
    output ContactPoint point "The sphere's support point against the plane normal and its foot on the plane";
  protected
    Real armA[3](each unit = "m") "The sphere's support point (centre minus radius times the normal), relative to the origin";
    Real gap(unit = "m") "Its distance from the plane";
  algorithm
    armA := arm - radius * planeNormal;
    gap := (origin - planePoint) * planeNormal + armA * planeNormal;
    point := ContactPoint(gap = gap, n = planeNormal, armA = armA, armB = origin + armA - gap * planeNormal);
    annotation(Documentation(info="<html>
<p>For a horizontal plane through the origin, use a unit normal of {0,0,1}. With the
sphere centre at its own frame origin 1.2 m above the plane and radius 0.5 m, the
returned <a href=\"modelica://Rumoca.Collision.ContactPoint\">ContactPoint</a> has gap
0.7 m. At height 0.4 m the gap is -0.1 m.</p>
</html>"));
  end planeSphere;

  function planeSpheres "The sphere samples of a shape for the point-force model against a plane"
    input ShapeKind kind "Kind of the shape";
    input Real r[3](each unit = "m") "Shape origin, resolved in the owning frame";
    input Real T[3, 3] "Rotation from the owning frame to the shape frame";
    input Real size[3](each unit = "m") "Dimensions of the shape";
    output Integer count "Number of spheres: maxPoints[Plane, kind]";
    output Real centre[8, 3](each unit = "m") "Sphere centres, resolved in the owning frame; rows after count are zero";
    output Real radius(unit = "m") "Radius of every one of the spheres";
  algorithm
    centre := zeros(8, 3);
    if kind == ShapeKind.Sphere then
      count := 1;
      centre[1, :] := r;
      radius := size[1];
    elseif kind == ShapeKind.Capsule then
      count := 2;
      centre[1, :] := r - size[2] * T[1, :];
      centre[2, :] := r + size[2] * T[1, :];
      radius := size[1];
    elseif kind == ShapeKind.Box then
      count := 8;
      for x in 0:1 loop
        for y in 0:1 loop
          for z in 0:1 loop
            centre[1 + 4 * x + 2 * y + z, :] := r + transpose(T) * {(2 * x - 1) * size[1], (2 * y - 1) * size[2],
              (2 * z - 1) * size[3]};
          end for;
        end for;
      end for;
      radius := 0;
    else
      count := 0;
      radius := 0;
    end if;
  end planeSpheres;

  function flipped "The same contact point with the two shapes exchanged"
    input ContactPoint point "A contact point of a shape a with a shape b";
    output ContactPoint other "The point of b with a: same gap, opposite normal, witness points exchanged";
  algorithm
    other := ContactPoint(gap = point.gap, n = -point.n, armA = point.armB, armB = point.armA);
  end flipped;

  function perpendicular "A unit vector perpendicular to a unit vector"
    input Real axis[3] "A unit vector";
    output Real n[3] "A unit vector perpendicular to it";
  protected
    Real across[3] "The input crossed with the world axis it is least along";
  algorithm
    // Among equal components the lower world axis is taken. The cross product is at least sqrt(2 / 3) long.
    if abs(axis[1]) <= abs(axis[2]) and abs(axis[1]) <= abs(axis[3]) then
      across := cross(axis, {1, 0, 0});
    elseif abs(axis[2]) <= abs(axis[3]) then
      across := cross(axis, {0, 1, 0});
    else
      across := cross(axis, {0, 0, 1});
    end if;
    n := across / sqrt(across * across);
  end perpendicular;

  function centredSpheres "Contact point of two spheres, given the normal to use when their centres coincide"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Centre of a relative to that origin, resolved in the world frame";
    input Real radiusA(unit = "m") "Radius of a";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Centre of b relative to that origin, resolved in the world frame";
    input Real radiusB(unit = "m") "Radius of b";
    input Real coincident[3] "Unit normal from b towards a to use when the centres coincide";
    output ContactPoint point "The support points of the two spheres along the normal";
  protected
    Real d[3](each unit = "m") "From the centre of b to the centre of a";
    Real distance(unit = "m") "Distance between the centres";
    Real n[3] "Unit normal from b towards a";
  algorithm
    // The origins are subtracted from each other first, so the small offsets between two bodies are not
    // added to large positions. Digits the caller's inputs have already lost are not recovered.
    d := (originA - originB) + (centreA - centreB);
    distance := sqrt(d * d);
    n := if distance > 0 then d / distance else coincident;
    point := ContactPoint(gap = distance - radiusA - radiusB, n = n, armA = centreA - radiusA * n,
      armB = centreB + radiusB * n);
  end centredSpheres;

  function sphereSphere "Contact point of a sphere (shape a) with a sphere (shape b): one point"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Centre of a relative to that origin, resolved in the world frame";
    input Real radiusA(unit = "m") "Radius of a";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Centre of b relative to that origin, resolved in the world frame";
    input Real radiusB(unit = "m") "Radius of b";
    output ContactPoint point "The support points of the two spheres on the line of their centres";
  algorithm
    // Coincident centres have no line of centres; the normal is then the world z axis by convention.
    point := centredSpheres(originA, centreA, radiusA, originB, centreB, radiusB, {0, 0, 1});
  end sphereSphere;

  function sweptSphereSphere "First contact of two spheres translating at constant velocities"
    input Real originA[3], centreA[3], radiusA, velocityA[3];
    input Real originB[3], centreB[3], radiusB, velocityB[3];
    input Real duration(min=0,unit="s");
    output Boolean hit;
    output Real timeOfImpact(unit="s") "First impact time from the input pose, or duration if clear";
  protected
    Real offset[3], velocity[3], axis[3], radius, distance, speed, approach, lateral, halfChord, travel;
  algorithm
    offset := (originA-originB)+(centreA-centreB);
    radius := radiusA+radiusB;
    distance := witnessLength(offset);
    hit := distance<=radius;
    timeOfImpact := if hit then 0 else duration;
    if not hit then
      velocity := velocityA-velocityB;
      speed := witnessLength(velocity);
      if speed>0 then
        axis := velocity/speed;
        approach := -(offset*axis);
        if approach>0 then
          lateral := witnessLength(cross(offset,axis));
          if lateral<=radius then
            halfChord := sqrt(max(0,radius-lateral))*sqrt(radius+lateral);
            // Rationalize the near root to avoid subtracting two nearly equal distances.
            travel := if halfChord<approach/2 then approach-halfChord
              else (distance-radius)*((distance+radius)/(approach+halfChord));
            if travel/speed<=duration then
              hit := true;
              timeOfImpact := travel/speed;
            end if;
          end if;
        end if;
      end if;
    end if;
    annotation(Documentation(info="<html><p>Solves the relative ray–sphere intersection. A pair already touching or overlapping hits at zero. A tangential hit at the end of the closed query interval counts. Both velocities are resolved in common fixed axes. Assumes constant radii and linear translation over the interval.</p></html>"));
  end sweptSphereSphere;

  function sphereCapsule "Contact point of a sphere (shape a) with a capsule (shape b): one point"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Centre of a relative to that origin, resolved in the world frame";
    input Real radiusA(unit = "m") "Radius of a";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Middle of the capsule's segment relative to that origin, resolved in the world frame";
    input Real axisB[3] "Unit vector along the capsule's segment, world frame";
    input Real halfLengthB(unit = "m") "Half length of the segment";
    input Real radiusB(unit = "m") "Radius of the capsule";
    output ContactPoint point "The sphere against the capsule's sphere nearest to it";
  protected
    Real s(unit = "m") "Position on the segment of its point nearest the centre of a";
  algorithm
    s := min(max(((originA - originB) + (centreA - centreB)) * axisB, -halfLengthB), halfLengthB);
    // A sphere centred on the capsule's segment has no nearest side; the normal is then across the axis,
    // which keeps the capsule's witness point on its surface.
    point := centredSpheres(originA, centreA, radiusA, originB, centreB + s * axisB, radiusB, perpendicular(axisB));
  end sphereCapsule;

  function sphereBox "Contact point of a sphere (shape a) with a box (shape b): one point"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Centre of a relative to that origin, resolved in the world frame";
    input Real radiusA(unit = "m") "Radius of a";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Centre of the box relative to that origin, resolved in the world frame";
    input Real TB[3, 3] "Rotation from the world frame to the box frame";
    input Real halfB[3](each unit = "m") "Half extents of the box along its axes";
    output ContactPoint point "The sphere against the point of the box nearest its centre";
  protected
    Real p[3](each unit = "m") "Centre of a relative to the centre of the box, box frame";
    Real q[3](each unit = "m") "The point of the box nearest the centre of a, box frame";
    Real d[3](each unit = "m") "From that point to the centre of a, box frame";
    Real distance(unit = "m") "Signed distance from the sphere centre to the box surface";
    Real clear[3](each unit = "m") "Signed inward clearance to the nearer face on each axis";
    Real deltaScale(unit = "m") "Largest outside offset at an edge or corner";
    Real scaled[3] "Outside offset scaled before taking its norm";
    Real lengthScaled;
    Integer axis "Nearest face axis; the lower index wins ties";
    Real side "Sign of the selected outward face normal";
    Real n[3] "Unit normal from the box towards a, world frame";
  algorithm
    p := TB * ((originA - originB) + (centreA - centreB));
    clear := {halfB[i] - abs(p[i]) for i in 1:3};
    if (clear[1] < 0 and clear[2] < 0) or (clear[1] < 0 and clear[3] < 0) or
        (clear[2] < 0 and clear[3] < 0) then
      // The nearest feature is an edge or corner.
      q := {min(max(p[i], -halfB[i]), halfB[i]) for i in 1:3};
      d := p - q;
      deltaScale := max(abs(d));
      if deltaScale > sqrt(Modelica.Constants.small) and deltaScale < sqrt(Modelica.Constants.inf/3) then
        distance := sqrt(d * d);
        n := transpose(TB) * (d / distance);
      else
        // Rescale extremes so squaring a finite nonzero offset cannot lose the normal.
        scaled := d / deltaScale;
        lengthScaled := sqrt(scaled * scaled);
        distance := deltaScale * lengthScaled;
        n := transpose(TB) * (scaled / lengthScaled);
      end if;
    else
      // Inside the box or outside a single face, the signed distance and normal
      // follow directly from the face plane, including a centre on the surface.
      axis := if clear[1] <= clear[2] and clear[1] <= clear[3] then 1
        elseif clear[2] <= clear[3] then 2 else 3;
      side := if p[axis] < 0 then -1 else 1;
      distance := -clear[axis];
      n := side * TB[axis, :];
      q := p;
      q[axis] := side * halfB[axis];
    end if;
    point := ContactPoint(gap = distance - radiusA, n = n, armA = centreA - radiusA * n,
      armB = centreB + transpose(TB) * q);
  end sphereBox;

  function surfacePoint "Deepest witness of a sphere against a height sample and solid box rows"
    input Real origin[3], arm[3], radius, ground;
    input Real boxes[:,7] "ENU centre, half extents and yaw. A zero extent disables a row";
    input Boolean checkBoxes=true;
    input Real velocities[size(boxes,1),3]=zeros(size(boxes,1),3) "Support motion in world axes";
    output ContactPoint contact;
    output Integer support "Zero for terrain, otherwise the row of the selected box";
    output Real supportVelocity[3] "Velocity at the selected support, zero on terrain";
  protected
    Real box[7], half[3];
    ContactPoint candidate;
  algorithm
    support:=0;
    supportVelocity:=zeros(3);
    contact:=planeSphere({0,0,ground},{0,0,1},origin,arm,radius);
    if checkBoxes then
      for i in 1:size(boxes,1) loop
        box:=boxes[i,:];
        half:=yawBoxHalfBounds(box)+fill(radius,3);
        if min(box[4:6])>0 and max(abs(origin+arm-box[1:3])-half)<=0 then
          candidate:=sphereBox(origin,arm,radius,box[1:3],zeros(3),yawBoxRotation(box),box[4:6]);
          if candidate.gap<contact.gap then
            contact:=candidate;
            support:=i;
            supportVelocity:=velocities[i,:];
          end if;
        end if;
      end for;
    end if;
  end surfacePoint;

  function capsuleCapsule "Contact point of a capsule (shape a) with a capsule (shape b): the nearest points of their segments"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Middle of a's segment relative to that origin, resolved in the world frame";
    input Real axisA[3] "Unit vector along a's segment, world frame";
    input Real halfLengthA(unit = "m") "Half length of a's segment";
    input Real radiusA(unit = "m") "Radius of a";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Middle of b's segment relative to that origin, resolved in the world frame";
    input Real axisB[3] "Unit vector along b's segment, world frame";
    input Real halfLengthB(unit = "m") "Half length of b's segment";
    input Real radiusB(unit = "m") "Radius of b";
    output ContactPoint point "The spheres of the two capsules at the nearest points of their segments";
  protected
    Real r[3](each unit = "m") "From the middle of b's segment to the middle of a's";
    Real b "Cosine of the angle between the segments";
    Real c(unit = "m") "r along a's axis";
    Real f(unit = "m") "r along b's axis";
    Real across[3] "a's axis crossed with b's: perpendicular to both, as long as the sine of their angle";
    Real sine2 "Squared sine of the angle between the segments";
    Real s(unit = "m") "Position on a's segment of its nearest point";
    Real t(unit = "m") "Position on b's segment of its nearest point";
  algorithm
    r := (originA - originB) + (centreA - centreB);
    b := axisA * axisB;
    c := axisA * r;
    f := axisB * r;
    across := cross(axisA, axisB);
    sine2 := across * across;
    // The squared distance of the points at s and t is convex in (s, t) on the rectangle of the two
    // segments: take the free minimum along a, clamp it, take the best t for it, then the best s for
    // that t. The free minimum is (b f - c) / (1 - b b), written with cross products, which do not
    // cancel at a small angle. Segments count as parallel only when the computed sine2 is zero: the
    // axes are parallel, or their angle is so small (below about 1e-162) that its square underflows.
    // Those have no free minimum and start from the middle of a, so of the nearest pairs they have in
    // common the one nearest that middle is returned. No bound on the rounding error of the returned
    // pair at very small angles is claimed.
    s := if sine2 > 0 then min(max(-(across * cross(r, axisB)) / sine2, -halfLengthA), halfLengthA) else 0;
    t := min(max(f + b * s, -halfLengthB), halfLengthB);
    s := min(max(b * t - c, -halfLengthA), halfLengthA);
    // Centrelines that meet have no nearest side; the normal is then across both axes (across one, for
    // parallel segments), which keeps both witness points on the surfaces.
    point := centredSpheres(originA, centreA + s * axisA, radiusA, originB, centreB + t * axisB, radiusB,
      if sine2 > 0 then across / sqrt(sine2) else perpendicular(axisA));
  end capsuleCapsule;

  function capsuleEndpoints "Capsule pair specified by endpoints and radius in a common frame"
    input Real a[7], b[7] "Endpoint xyz, endpoint xyz, radius";
    output ContactPoint point "Witnesses relative to the common frame origin";
  protected
    Real da[3], db[3], la, lb;
  algorithm
    da := a[4:6]-a[1:3];
    db := b[4:6]-b[1:3];
    la := sqrt(da*da);
    lb := sqrt(db*db);
    point := capsuleCapsule(zeros(3),(a[1:3]+a[4:6])/2,
      if la>0 then da/la else {1,0,0},la/2,a[7],
      zeros(3),(b[1:3]+b[4:6])/2,if lb>0 then db/lb else {1,0,0},lb/2,b[7]);
  end capsuleEndpoints;

  function capsuleAabb "Bounding box of a capsule in the endpoint frame"
    input Real capsule[7] "Endpoint xyz, endpoint xyz, radius";
    output Real bounds[6] "Lower xyz, upper xyz";
  algorithm
    bounds := cat(1,{min(capsule[i],capsule[i+3])-capsule[7] for i in 1:3},
      {max(capsule[i],capsule[i+3])+capsule[7] for i in 1:3});
  end capsuleAabb;

  function closestSegmentBoxCenterline "Point of minimum signed point-to-box distance along a segment"
    input Real a[3](each unit="m"), b[3](each unit="m") "Endpoints in box coordinates";
    input Real half[3](each unit="m") "Box half extents";
    output Real nearest[3](each unit="m") "A minimizing point on the segment";
  protected
    Real direction[3], breaks[8], key, lo, hi, t, p[3], residual[3], derivative[3];
    Real best, gap, curvature, planeOffset[6], planeSlope[6], denominator;
    Integer index;
  algorithm
    direction := b - a;
    breaks := {0, 1, 0, 0, 0, 0, 0, 0};
    for axis in 1:3 loop
      if direction[axis] <> 0 then
        breaks[2*axis+1] := min(1, max(0, (-half[axis]-a[axis])/direction[axis]));
        breaks[2*axis+2] := min(1, max(0, (half[axis]-a[axis])/direction[axis]));
      end if;
    end for;
    for i in 2:8 loop
      key := breaks[i];
      index := i;
      while index > 1 loop
        if breaks[index-1] <= key then break; end if;
        breaks[index] := breaks[index-1];
        index := index-1;
      end while;
      breaks[index] := key;
    end for;
    nearest := a;
    best := Modelica.Constants.inf;
    // Between box-plane crossings the set of outside axes is constant.
    // Squared Euclidean distance is quadratic on each such interval.
    for i in 1:7 loop
      lo := breaks[i];
      hi := breaks[i+1];
      t := (lo + hi)/2;
      p := a + t*direction;
      residual := {p[k]-min(half[k], max(-half[k],p[k])) for k in 1:3};
      derivative := {if residual[k] <> 0 then direction[k] else 0 for k in 1:3};
      curvature := derivative*derivative;
      if curvature > 0 then
        t := min(hi,max(lo,t-(residual*derivative)/curvature));
        p := a + t*direction;
      end if;
      residual := abs(p) - half;
      gap := if max(residual) <= 0 then max(residual) else witnessLength({max(0,residual[k]) for k in 1:3});
      if gap < best then
        best := gap;
        nearest := p;
      end if;
    end for;
    if best <= 0 then
      // Inside, the signed distance is the maximum of the six face planes.
      // Its minimum occurs at an endpoint or a switch between two planes.
      planeOffset := cat(1, a-half, -a-half);
      planeSlope := cat(1, direction, -direction);
      for i in 1:6 loop
        for j in (i+1):6 loop
          denominator := planeSlope[i]-planeSlope[j];
          if denominator <> 0 then
            t := min(1,max(0,(planeOffset[j]-planeOffset[i])/denominator));
            p := a+t*direction;
            gap := max(abs(p)-half);
            if gap < best then
              best := gap;
              nearest := p;
            end if;
          end if;
        end for;
      end for;
    end if;
  end closestSegmentBoxCenterline;

  function capsuleBox "Contact of a capsule (a) with an oriented box (b)"
    input Real originA[3], centreA[3], axisA[3], halfLengthA, radiusA;
    input Real originB[3], centreB[3], TB[3,3], halfB[3];
    output ContactPoint point;
  protected
    Real middle[3], offset[3], nearest[3];
  algorithm
    middle := TB*((originA-originB)+(centreA-centreB));
    offset := halfLengthA*(TB*axisA);
    nearest := closestSegmentBoxCenterline(middle-offset,middle+offset,halfB);
    point := sphereBox(originA,centreA+transpose(TB)*(nearest-middle),radiusA,originB,centreB,TB,halfB);
    annotation(Documentation(info="<html><p>The gap is the minimum signed point-to-box distance along the capsule centreline minus its radius. This gives exact separation outside the box. When the centreline is contained or crosses the box, the contact uses the deepest centreline sphere. Its depth is a local recovery measure, distinct from the minimum translation of the whole capsule.</p></html>"));
  end capsuleBox;

  function cylinderBox "Contact of a flat-capped cylinder (shape a) with an oriented box (shape b): one point"
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Centre of the cylinder relative to that origin, resolved in the world frame";
    input Real axisA[3] "Unit axis of the cylinder, world frame";
    input Real halfLengthA(unit = "m") "Half the cylinder's length along its axis";
    input Real radiusA(unit = "m") "Radius of the cylinder";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Centre of the box relative to that origin, resolved in the world frame";
    input Real TB[3, 3] "Rotation from the world frame to the box frame";
    input Real halfB[3](each unit = "m") "Half extents of the box along its axes";
    input Real width(unit = "m") = 1e-3 "Depth over which the witness blends between a cap's centre and its rim, or a side's middle and its end";
    input Real tolerance(unit = "m") = 1e-10 "Stopping tolerance of the distance and penetration searches";
    input Integer maxIterations = 64 "Iteration cap of each search; a curved rim or side needs more than a polytope";
    output ContactPoint point "Signed gap and normal of the convex query; the witness is the blended support of the cylinder";
    output Boolean converged "False when a search stopped at its cap: the gap is then not certified";
  protected
    Real p[3](each unit = "m") "Centre of a relative to the centre of the box, box frame";
    Real a[3] "Cylinder axis, box frame";
    Real u[3];
    Real R[3, 3] "Rotation from the cylinder's frame (axis third) to the box frame";
    Real gap(unit = "m");
    Real pointA[3];
    Real pointB[3];
    Real n[3] "Unit normal from the box towards a, box frame";
    Real featureA[3, 3];
    Real featureB[3, 3];
    Real along "Component of -n along the axis";
    Real across[3] "Component of -n across the axis";
    Real acrossLength;
    Real witness[3](each unit = "m") "Blended deepest point of a toward the box, box frame";
  algorithm
    assert(halfLengthA >= 0 and radiusA >= 0 and width > 0 and tolerance > 0 and maxIterations > 0,
      "A cylinder-box query needs a nonnegative size and positive search limits");
    p := TB * ((originA - originB) + (centreA - centreB));
    a := TB * axisA;
    u := perpendicular(a);
    R := transpose({u, cross(a, u), a});
    (gap, pointA, pointB, n, converged, featureA, featureB) := ConvexPolytope.signedDistanceWithFeatures(
      zeros(1, 3), zeros(1, 3), p, tolerance, maxIterations, true,
      shapeA = {0, 0, 0, radiusA, radiusA, halfLengthA, 3}, rotationA = R, originA = p,
      shapeB = {0, 0, 0, halfB[1], halfB[2], halfB[3], 0});
    // A flat cap on a face, or a side along one, touches over a whole region, and the search's witness can lie
    // anywhere in it. Blend toward the region's centre instead, so the contact moment is continuous as a turns.
    along := -(a * n);
    across := -n - along * a;
    acrossLength := sqrt(across * across);
    witness := p + halfLengthA * max(-1, min(1, halfLengthA * along / width)) * a;
    if acrossLength > 0 then
      witness := witness + radiusA * min(1, radiusA * acrossLength / width) * across / acrossLength;
    end if;
    point := ContactPoint(gap = gap, n = transpose(TB) * n,
      armA = centreA + transpose(TB) * (witness - p),
      armB = centreB + transpose(TB) * (witness - gap * n));
    annotation(Documentation(info="<html><p>The gap and normal come from the convex distance search (GJK, then EPA when the shapes
overlap) on the cylinder's exact support function, as in Bullet and FCL. The witness on a is its support point toward the box,
blended over <code>width</code> between a cap's centre and its rim and between a side's middle and its end, so a cap resting flat
on a face gives the cap's centre and the point moves continuously as the cylinder tilts. The witness on b is the witness on a
moved back along the normal by the gap. Inside the blend the witness moves with the normal at a gain of
<code>radiusA^2/width</code>, so the normal's error from the penetration search, about the square root of
<code>tolerance/radiusA</code> on a curved rim, sets how closely the witness can be located.</p></html>"));
  end cylinderBox;

  function shapePair "Contact point of a shape a with a shape b, each on its own frame, for the pairs of kinds that have one point"
    input ShapeKind kindA "Kind of a";
    input Real originA[3](each unit = "m") "Origin of the frame that owns a, world frame";
    input Real centreA[3](each unit = "m") "Origin of a relative to originA, resolved in the world frame";
    input Real TA[3, 3] "Rotation from the world frame to a's shape frame";
    input Real sizeA[3](each unit = "m") "Dimensions of a";
    input ShapeKind kindB "Kind of b";
    input Real originB[3](each unit = "m") "Origin of the frame that owns b, world frame";
    input Real centreB[3](each unit = "m") "Origin of b relative to originB, resolved in the world frame";
    input Real TB[3, 3] "Rotation from the world frame to b's shape frame";
    input Real sizeB[3](each unit = "m") "Dimensions of b";
    output ContactPoint point "The pair's contact point";
  algorithm
    // A capsule's segment lies along its shape x axis: the first row of its rotation.
    if kindA == ShapeKind.Sphere and kindB == ShapeKind.Sphere then
      point := sphereSphere(originA, centreA, sizeA[1], originB, centreB, sizeB[1]);
    elseif kindA == ShapeKind.Sphere and kindB == ShapeKind.Capsule then
      point := sphereCapsule(originA, centreA, sizeA[1], originB, centreB, TB[1, :], sizeB[2], sizeB[1]);
    elseif kindA == ShapeKind.Capsule and kindB == ShapeKind.Sphere then
      point := flipped(sphereCapsule(originB, centreB, sizeB[1], originA, centreA, TA[1, :], sizeA[2], sizeA[1]));
    elseif kindA == ShapeKind.Sphere and kindB == ShapeKind.Box then
      point := sphereBox(originA, centreA, sizeA[1], originB, centreB, TB, sizeB);
    elseif kindA == ShapeKind.Box and kindB == ShapeKind.Sphere then
      point := flipped(sphereBox(originB, centreB, sizeB[1], originA, centreA, TA, sizeA));
    elseif kindA == ShapeKind.Capsule and kindB == ShapeKind.Capsule then
      point := capsuleCapsule(originA, centreA, TA[1, :], sizeA[2], sizeA[1], originB, centreB, TB[1, :], sizeB[2],
        sizeB[1]);
    elseif kindA == ShapeKind.Capsule and kindB == ShapeKind.Box then
      point := capsuleBox(originA, centreA, TA[1, :], sizeA[2], sizeA[1], originB, centreB, TB, sizeB);
    elseif kindA == ShapeKind.Box and kindB == ShapeKind.Capsule then
      point := flipped(capsuleBox(originB, centreB, TB[1, :], sizeB[2], sizeB[1], originA, centreA, TA, sizeA));
    else
      assert(false,
        "Collision.shapePair supports sphere-sphere, sphere-capsule, sphere-box, capsule-capsule and capsule-box");
      // Not reached: the assertion above stops the evaluation. A function assigns its output on every path.
      point := ContactPoint(gap = 0, n = zeros(3), armA = zeros(3), armB = zeros(3));
    end if;
  end shapePair;

  function orientedBoxSupport "Separating-axis gap and support witness for two oriented boxes in a common frame"
    input Real center[3],half[3],axes[3,3],plate[3],extent[3],plateAxes[3,3];
    input Real contactMargin(unit="m")=.003 "Return early if an axis separates the boxes by more than this distance";
    output Real hit[7] "Axis gap, B-to-A normal, and witness on A; the witness is valid within the contact margin";
  protected
    Boolean better;
    Real delta[3],axis[3],normal[3],length,signedDistance,orientation,gap,p[3],onPlate[3],projection;
  algorithm
    delta:=center-plate;
    hit:={-1e5,0,0,0,0,0,0};
    for k in 1:15 loop
      if k<=3 then
        axis:=plateAxes[k,:];
      elseif k<=6 then
        axis:=axes[k-3,:];
      else
        axis:=cross(axes[1+div(k-7,3),:],plateAxes[1+mod(k-7,3),:]);
      end if;
      length:=sqrt(axis*axis);
      normal:=axis/max(length,1e-8);
      signedDistance:=normal*delta;
      gap:=abs(signedDistance)-abs(axes*normal)*half-abs(plateAxes*normal)*extent;
      better:=length>1e-8 and gap>hit[1];
      hit[1]:=if better then gap else hit[1];
      orientation:=if signedDistance>=0 then 1.0 else -1.0;
      for component in 1:3 loop
        hit[component+1]:=if better then orientation*normal[component] else hit[component+1];
      end for;
      if better and gap>contactMargin then return; end if;
    end for;
    // On a supporting face, use the closest location to the obstacle. This
    // keeps the lever arm on the struck part when a narrow rail hits a wall.
    onPlate:=plate;
    for i in 1:3 loop
      onPlate:=onPlate+plateAxes[i,:]*min(extent[i],max(-extent[i],plateAxes[i,:]*delta));
    end for;
    normal:=hit[2:4];
    p:=center;
    for i in 1:3 loop
      projection:=axes[i,:]*normal;
      if abs(projection)>1e-7 then
        p:=p-sign(projection)*half[i]*axes[i,:];
      else
        p:=p+min(half[i],max(-half[i],axes[i,:]*(onPlate-center)))*axes[i,:];
      end if;
    end for;
    hit[5:7]:=p;
    annotation(Documentation(info="<html><p>The overlap test uses the 15 oriented-box separating axes described in section 5 of Gottschalk, Lin, and Manocha (1996), <a href=\"https://doi.org/10.1145/237170.237244\">OBBTree</a>. The reported gap is a projection on a tested axis. The query can return on the first axis that exceeds the margin.</p></html>"));
  end orientedBoxSupport;

  function boxSetOverlapDepth "Largest separating-axis overlap of two sets of co-oriented boxes"
    input Real centresA[:,3], halfA[size(centresA,1),3], TA[3,3];
    input Real centresB[:,3], halfB[size(centresB,1),3], TB[3,3];
    input Real minimumDepth=0 "Reject pairs without at least this much projected overlap";
    output Real depth "Zero when no pair passes the overlap test";
  protected
    Real boundsA[size(centresA,1),3], boundsB[size(centresB,1),3], delta[3], hit[7];
  algorithm
    depth := 0;
    for i in 1:size(centresA,1) loop
      boundsA[i,:] := transpose(abs(TA))*halfA[i,:];
    end for;
    for j in 1:size(centresB,1) loop
      boundsB[j,:] := transpose(abs(TB))*halfB[j,:];
    end for;
    for i in 1:size(centresA,1) loop
      for j in 1:size(centresB,1) loop
        delta := abs(centresA[i,:]-centresB[j,:]);
        if max(delta-boundsA[i,:]-boundsB[j,:]) < -minimumDepth then
          hit := orientedBoxSupport(centresA[i,:],halfA[i,:],TA,centresB[j,:],halfB[j,:],TB,-minimumDepth);
          if hit[1] < -minimumDepth then depth := max(depth,-hit[1]); end if;
        end if;
      end for;
    end for;
  end boxSetOverlapDepth;

  function triangleConvex "Contact between a triangle and outward-facing planes of a closed convex body"
    input Real tri[3,3](each unit="m") "Triangle vertices relative to shape A, resolved in the common frame";
    input Real face[:,4] "Plane rows {nx, ny, nz, offset}, with unit outward normals";
    input Real originB[3](each unit="m") "Origin of shape B relative to shape A in the common frame";
    output ContactPoint contact "Deepest face witness with negative gap, or zero gap and normal for a miss";
  protected
    Real polygon[size(face,1)+3,3],clipped[size(face,1)+3,3];
    Real a[3],b[3],n[3],pa,pb,point[3],depth,best;
    Integer count,newCount;
    Boolean allInside,allOutside;
  algorithm
    contact:=ContactPoint(0,zeros(3),zeros(3),zeros(3));
    // Reject a triangle on its original vertices before allocating work to
    // clip the polygon against the earlier faces of the convex body.
    for f in 1:size(face,1) loop
      n:=face[f,1:3];
      if tri[1,:]*n-face[f,4]>0 and tri[2,:]*n-face[f,4]>0 and tri[3,:]*n-face[f,4]>0 then return;end if;
    end for;
    polygon:=zeros(size(face,1)+3,3);clipped:=polygon;
    count:=3;polygon[1:3,:]:=tri;
    for f in 1:size(face,1) loop
      n:=face[f,1:3];newCount:=0;
      allInside:=true;allOutside:=true;
      for i in 1:count loop
        pb:=polygon[i,:]*n-face[f,4];
        allInside:=allInside and pb<=0;allOutside:=allOutside and pb>0;
      end for;
      if allOutside then return;end if;
      if not allInside then
        a:=polygon[count,:];pa:=a*n-face[f,4];
        for i in 1:count loop
          b:=polygon[i,:];pb:=b*n-face[f,4];
          if (pa<0 and pb>0) or (pa>0 and pb<0) then
            newCount:=newCount+1;
            clipped[newCount,:]:=a+(b-a)*(pa/(pa-pb));
          end if;
          if pb<=0 then
            newCount:=newCount+1;clipped[newCount,:]:=b;
          end if;
          a:=b;pa:=pb;
        end for;
        if newCount<3 then return;end if;
        count:=newCount;
        for i in 1:count loop polygon[i,:]:=clipped[i,:];end for;
      end if;
    end for;
    point:=zeros(3);
    for i in 1:count loop point:=point+polygon[i,:];end for;
    point:=point/count;
    best:=1e6;n:=zeros(3);
    for f in 1:size(face,1) loop
      depth:=face[f,4]-face[f,1:3]*point;
      if depth<best then best:=depth;n:=face[f,1:3];end if;
    end for;
    if best>0 then
      contact:=ContactPoint(-best,n,point,point+best*n-originB);
    end if;
    annotation(Inline=false,Documentation(info="<html><p>Clips the triangle successively against the outer planes using the method in Sutherland and Hodgman (1974), <a href=\"https://doi.org/10.1145/360767.360802\">Reentrant Polygon Clipping</a>. The centroid of the surviving polygon is the witness on the triangle.</p></html>"));
  end triangleConvex;
  function sphereBoundsOverlap "Test for overlap of two enclosing spheres"
    input Real centreA[3](each unit="m"),radiusA(unit="m");
    input Real centreB[3](each unit="m"),radiusB(unit="m");
    input Boolean includeTouching=true "Count tangent spheres as overlapping";
    output Boolean overlap;
  protected
    Real delta[3];
    Real distanceSquared(unit="m2");
    Real combinedRadius(unit="m");
    Real combinedRadiusSquared(unit="m2");
  algorithm
    delta:=centreA-centreB;
    distanceSquared:=delta*delta;
    combinedRadius:=radiusA+radiusB;
    combinedRadiusSquared:=combinedRadius*combinedRadius;
    overlap:=if includeTouching then distanceSquared<=combinedRadiusSquared else distanceSquared<combinedRadiusSquared;
    annotation(Documentation(info="<html><p>Compares squared centre distance with the squared sum of the radii. By default, touching spheres are candidates. Set <code>includeTouching=false</code> for strict overlap. See Ericson, <a href=\"https://realtimecollisiondetection.net/books/rtcd/toc/index.html\">Real-Time Collision Detection</a>, section 4.3.</p></html>"));
  end sphereBoundsOverlap;

  function yawBoxRotation "World-to-box rotation of a box row: centre[3], half extents[3], then yaw about the world z axis"
    input Real row[7] "Centre, half extents, yaw [rad]";
    output Real toBox[3,3];
  protected
    Real c, s;
  algorithm
    c := cos(row[7]); s := sin(row[7]);
    toBox := [c,s,0; -s,c,0; 0,0,1];
  end yawBoxRotation;

  function yawBoxHalfBounds "Half extents of the world axis-aligned bounds of a box row"
    input Real row[7] "Centre, half extents, yaw [rad]";
    output Real half[3];
  algorithm
    half := {abs(cos(row[7]))*row[4]+abs(sin(row[7]))*row[5], abs(sin(row[7]))*row[4]+abs(cos(row[7]))*row[5], row[6]};
  end yawBoxHalfBounds;

  function enclosingBoxCandidate "Whether a sphere overlaps the axis-aligned bounds of any enabled support"
    input Real position[3],boxes[:,7],radius;
    output Boolean possible;
  algorithm
    possible:=false;
    for i in 1:size(boxes,1) loop
      if min(boxes[i,4:6])>0 and max(abs(boxes[i,1:3]-position)-yawBoxHalfBounds(boxes[i,:]))<=radius then
        possible:=true;
        return;
      end if;
    end for;
  end enclosingBoxCandidate;

  function yawBoxSeparation "Plan-view overlap of two box rows by separating axes, with the push that frees box a"
    input Real a[7] "Moving box row: centre, half extents, yaw [rad]";
    input Real b[7] "Fixed box row";
    input Real order=0 "0 when b is fixed. When b is another moving box that runs this same test against a: negative when a comes first of the two, positive when it comes second";
    output Real depth(unit="m") "Smallest overlap over the four plan axes; zero or less when separate";
    output Real normal[2] "Unit plan direction that moves a out of b along that smallest overlap";
  protected
    Real axes[4,2], offset[2], extentA, extentB, overlap, along;
    constant Real same(unit="m")=1e-9 "Centres closer than this along an axis do not differ along it";
  algorithm
    // Each box's local x and y axes in plan, as the rows of yawBoxRotation.
    axes := {{cos(a[7]),sin(a[7])},{-sin(a[7]),cos(a[7])},{cos(b[7]),sin(b[7])},{-sin(b[7]),cos(b[7])}};
    offset := a[1:2]-b[1:2];
    normal := {1,0};
    if b[4] <= 0 or b[5] <= 0 then
      // A fixed row with no plan extent is no box. It is how an unused row of a fixed-size set is written.
      depth := 0;
    else
      depth := Modelica.Constants.inf;
      for k in 1:4 loop
        extentA := a[4]*abs(axes[k,:]*axes[1,:])+a[5]*abs(axes[k,:]*axes[2,:]);
        extentB := b[4]*abs(axes[k,:]*axes[3,:])+b[5]*abs(axes[k,:]*axes[4,:]);
        along := offset*axes[k,:];
        overlap := extentA+extentB-abs(along);
        // Two moving boxes must leave in opposite directions. An axis along which their centres do not
        // differ gives both the same direction, so it cannot decide between them.
        if overlap < depth and (order == 0 or abs(along) > same or overlap <= 0) then
          depth := overlap;
          normal := if along >= 0 then axes[k,:] else -axes[k,:];
        end if;
      end for;
      if depth >= Modelica.Constants.inf then
        // Centred on each other: no axis parts them, so their order does, along the first one's length
        // whichever way the second is turned. The first backs out along it and the second goes forward
        // along it, each by the overlap measured on that one axis, which is the same from both sides.
        if order < 0 then
          depth := a[4]+b[4]*abs(axes[1,:]*axes[3,:])+b[5]*abs(axes[1,:]*axes[4,:]);
          normal := -axes[1,:];
        else
          depth := b[4]+a[4]*abs(axes[3,:]*axes[1,:])+a[5]*abs(axes[3,:]*axes[2,:]);
          normal := axes[3,:];
        end if;
      end if;
    end if;
    annotation(Documentation(info="<html><p>Both boxes extend over the full height of interest, so the test is in plan only. The yaw turns each box's local x axis from east towards north. The four candidate axes are the two boxes' edge normals; for two rectangles they decide overlap exactly.</p></html>"));
  end yawBoxSeparation;

  function yawBoxDeepest "Deepest horizontal overlap with an optionally height-filtered set of box rows"
    input Real a[7] "Moving box row";
    input Real boxes[:,7] "Fixed box rows";
    input Boolean moving=false "True when the rows are other moving boxes that run this same test against a";
    input Real id=0 "The id of a, when the rows are moving boxes";
    input Real ids[size(boxes,1)]=zeros(size(boxes,1)) "The id of each row, when they are moving boxes. The lower id of a pair comes first";
    input Boolean checkHeight=false "Require a positive overlap of the vertical intervals";
    output Real depth(unit="m") "Deepest overlap; zero when there is none";
    output Real normal[2] "Push that frees a from that box";
  protected
    Real d, n[2];
  algorithm
    depth := 0;
    normal := {0,0};
    for k in 1:size(boxes,1) loop
      // Two moving boxes are told apart by their ids alone when nothing else parts them.
      assert(not moving or id <> ids[k] or boxes[k,4] <= 0 or boxes[k,5] <= 0,
        "Two moving boxes have the same id " + String(id) + ": each vehicle needs an id no other vehicle has");
      if not checkHeight or (a[6] > 0 and boxes[k,6] > 0 and abs(a[3]-boxes[k,3]) < a[6]+boxes[k,6]) then
        (d, n) := yawBoxSeparation(a, boxes[k,:], if not moving then 0 elseif id < ids[k] then -1 else 1);
        if d > depth then
          depth := d;
          normal := n;
        end if;
      end if;
    end for;
  end yawBoxDeepest;

  function aabbOverlap "Inclusive intersection test for two closed axis-aligned boxes"
    input Real lowerA[3](each unit="m"),upperA[3](each unit="m");
    input Real lowerB[3](each unit="m"),upperB[3](each unit="m");
    output Boolean overlap;
  algorithm
    overlap:=true;
    for axis in 1:3 loop
      if lowerA[axis]>upperB[axis] or lowerB[axis]>upperA[axis] then
        overlap:=false;
        return;
      end if;
    end for;
    annotation(Documentation(info="<html><p>Tests for overlap along each of the three coordinate axes. See Ericson, <a href=\"https://realtimecollisiondetection.net/books/rtcd/toc/index.html\">Real-Time Collision Detection</a>, section 4.2.</p></html>"));
  end aabbOverlap;

  function axialSolidSupport "Support witness of a sphere, box, or body-axis-aligned cylinder"
    input Real shape[7] "Local centre [m], three half-extents [m], axis (0 box, -1 sphere, 1..3 cylinder)";
    input Real direction[3] "Unit search direction in the body frame";
    output Real witness[3](each unit="m") "Point resolved in the body frame";
  protected
    Integer axis;
    Real offset[3], length, radius;
  algorithm
    axis := integer(shape[7]);
    if axis == -1 then
      offset := shape[4]*direction;
    elseif axis == 0 then
      for i in 1:3 loop
        offset[i] := if abs(direction[i])>1e-7 then sign(direction[i])*shape[3+i] else 0;
      end for;
    else
      // A new array, not a copy of the input to modify: a tool that shares the copy with direction would
      // zero direction[axis] too and lose the cap.
      offset := {if i == axis then 0 else direction[i] for i in 1:3};
      length := sqrt(offset*offset);
      radius := if axis==1 then shape[5] else shape[4];
      offset := if length>1e-7 then (radius/length)*offset else zeros(3);
      offset[axis] := if abs(direction[axis])>1e-7 then sign(direction[axis])*shape[3+axis] else 0;
    end if;
    witness := shape[1:3]+offset;
  end axialSolidSupport;

  function convexMeshAssemblyContact "Deepest support witness of an assembly against the face planes of a static convex mesh"
    input Real position[3](each unit="m") "Body origin in the world frame";
    input Real worldToBody[3,3];
    input Real shapes[:,7] "Rows as specified by axialSolidSupport";
    input Real meshPosition[3](each unit="m");
    input Real worldToMesh[3,3] "Inverse linear mesh transform, including scale";
    input Real planes[:,4] "Mesh-local outward plane normals and offsets";
    input Real margin(unit="m")=0 "Maximum returned contact distance";
    output ContactPoint contact "World-frame witnesses relative to the two origins";
  protected
    Real faces[size(planes,1),4], local[3], gradient[3], gradientLength;
    Real gap, planeGap, arm[3], normal[3], witness[3], bestGap, bestArm[3], bestNormal[3];
    Real worldArm[3], worldNormal[3];
  algorithm
    local := worldToMesh*(position-meshPosition);
    for face in 1:size(planes,1) loop
      gradient := transpose(worldToMesh)*planes[face,1:3];
      gradientLength := sqrt(gradient*gradient);
      faces[face,:] := cat(1,worldToBody*gradient,{local*planes[face,1:3]-planes[face,4]})/gradientLength;
    end for;
    bestGap := margin;
    bestArm := zeros(3);
    bestNormal := zeros(3);
    for part in 1:size(shapes,1) loop
      gap := 0;
      arm := zeros(3);
      normal := zeros(3);
      for face in 1:size(planes,1) loop
        witness := axialSolidSupport(shapes[part,:],-faces[face,1:3]);
        planeGap := witness*faces[face,1:3]+faces[face,4];
        if face==1 or planeGap>gap then
          gap := planeGap;
          arm := witness;
          normal := faces[face,1:3];
        end if;
        if gap>=bestGap then break; end if;
      end for;
      if gap<bestGap then
        bestGap := gap;
        bestArm := arm;
        bestNormal := normal;
      end if;
    end for;
    worldArm := transpose(worldToBody)*bestArm;
    worldNormal := transpose(worldToBody)*bestNormal;
    contact := ContactPoint(bestGap,worldNormal,worldArm,position-meshPosition+worldArm-bestGap*worldNormal);
    annotation(Documentation(info="<html><p>Evaluates the mesh face planes as separating axes. This is conservative at edges and corners. It returns a single contact for the assembly so overlapping parts do not multiply the reaction. Supply a nonempty, closed, convex mesh with outward-oriented faces.</p></html>"));
  end convexMeshAssemblyContact;

  function convexMeshSceneWrench "Force and moment of a compound body against transformed instances of a static convex mesh"
    input Real position[3](each unit="m") "Body origin in the world frame";
    input Real worldToBody[3,3];
    input Real velocity[3](each unit="m/s") "Velocity of the origin in world axes";
    input Real angularVelocity[3](each unit="rad/s") "Angular velocity in world axes";
    input Real shapes[:,7] "Body-local solid data as specified by axialSolidSupport";
    input Real reach(unit="m") "Radius enclosing the assembly about its origin";
    input Real meshes[:,13] "World centre, enclosing radius, and row-major inverse linear transform";
    input Real planes[:,4] "Outward planes of the shared convex mesh";
    input Material material;
    input Real margin(unit="m");
    input Real penetrationLimit(unit="m") "Positive cap on penetration in the compliant force law";
    output Real force[3](each unit="N") "Total contact force in world axes";
    output Real moment[3](each unit="N.m") "Total contact moment about the body origin in world axes";
  protected
    Real worldToMesh[3,3], load[3];
    ContactPoint point;
  algorithm
    force := zeros(3);
    moment := zeros(3);
    for mesh in 1:size(meshes,1) loop
      if sphereBoundsOverlap(position,reach+margin,meshes[mesh,1:3],meshes[mesh,4]) then
        worldToMesh := {{meshes[mesh,4+3*(row-1)+col] for col in 1:3} for row in 1:3};
        point := convexMeshAssemblyContact(position,worldToBody,shapes,
          meshes[mesh,1:3],worldToMesh,planes,margin);
        if point.gap<margin then
          point.gap := max(-penetrationLimit,point.gap);
          load := contactForce(point,velocity+cross(angularVelocity,point.armA),material);
          force := force+load;
          moment := moment+cross(point.armA,load);
        end if;
      end if;
    end for;
  end convexMeshSceneWrench;

  function rollingCylinderContact "Compliant tread contact against a terrain plane"
    input Real centre[3](each unit="m"), axis[3] "Wheel centre and unit axle in world axes";
    input Real velocity[3](each unit="m/s"), angularVelocity[3](each unit="rad/s");
    input Real groundHeight(unit="m") "World z intercept of the ground plane at x = y = 0";
    input Real radius(unit="m"), halfWidth(unit="m");
    input Real stiffness(unit="N/m"), damping(unit="s/m"), eps(unit="m");
    input Real rollSpeed(unit="m/s"), lateralSpeed(unit="m/s") "Slip scales in the two tread directions";
    input Real groundSlope[2] "dz/dx and dz/dy of the ground plane; zero is horizontal";
    output Real arm[3](each unit="m"), force[3](each unit="N");
    output Real normal(unit="N") "Load along the ground normal";
  protected
    Real n[3], radial[3], rolling[3], lateral[3], contactVelocity[3];
    Real axial, span, penetration, slipForward, slipSide;
  algorithm
    n := {-groundSlope[1],-groundSlope[2],1}/sqrt(1+groundSlope*groundSlope);
    axial := axis*n;
    radial := n-axial*axis;
    span := sqrt(radial*radial+1e-10);
    // Support of the tire cylinder in the plane-normal direction.
    arm := -radius*radial/span-halfWidth*axial*axis/sqrt(axial^2+.04^2);
    penetration := groundHeight*n[3]-(centre+arm)*n;
    force := zeros(3);
    normal := 0;
    if penetration> -50*eps then
      contactVelocity := velocity+cross(angularVelocity,arm);
      normal := stiffness*contactSoftplus(penetration,eps)*contactSoftplus(1-damping*(contactVelocity*n),.05);
      rolling := cross(axis,n)/span;
      lateral := cross(n,rolling);
      slipForward := (contactVelocity*rolling)/rollSpeed;
      slipSide := (contactVelocity*lateral)/lateralSpeed;
      force := normal*n-normal*(slipForward*rolling+slipSide*lateral)/sqrt(1+slipForward^2+slipSide^2);
    end if;
  end rollingCylinderContact;

  function boundsProjectionMin "Minimum projection of a local box onto a supplied axis"
    input Real lower[3](each unit="m"),upper[3](each unit="m");
    input Real axis[3];
    output Real minimum(unit="m");
  algorithm
    minimum:=sum({min(lower[i]*axis[i],upper[i]*axis[i]) for i in 1:3});
  end boundsProjectionMin;

  function pointConvexPlanes "Signed plane gap for a point against an affine convex body"
    input Real delta[3](each unit="m") "Point relative to the convex body's origin, in the common frame";
    input Real worldToBody[3,3] "Affine linear part mapping the query into the hull frame";
    input Real planes[:,4] "Outward plane normals and offsets in the hull frame";
    input Real limit(unit="m")=0 "A plane reaching this signed gap rejects the candidate";
    output ContactPoint point;
  protected
    Real local[3],gradient[3],length,gap,bestGap,normal[3];
    Integer face;
    Boolean rejected;
  algorithm
    bestGap:=-1e6;
    normal:={0,0,1};
    local:=worldToBody*delta;
    face:=1;
    rejected:=false;
    while face<=size(planes,1) and not rejected loop
      gradient:=transpose(worldToBody)*planes[face,1:3];
      length:=sqrt(gradient*gradient);
      gap:=(planes[face,1:3]*local-planes[face,4])/length;
      if gap>bestGap then
        bestGap:=gap;
        normal:=gradient/length;
      end if;
      rejected:=bestGap>=limit;
      face:=face+1;
    end while;
    point:=ContactPoint(bestGap,normal,zeros(3),delta-bestGap*normal);
    annotation(Documentation(info="<html><p>Projects onto each oriented face plane. The transpose of the world-to-body map converts the plane gradient to the common frame before normalization. A gap below the limit is the maximum over all faces. A gap at or above the limit certifies rejection. See Ericson, <a href=\"https://realtimecollisiondetection.net/books/rtcd/toc/index.html\">Real-Time Collision Detection</a>, sections 3.6 and 5.1.</p></html>"));
  end pointConvexPlanes;

  function vertexAxisGap "Signed interval gap along a separating axis"
    input Real a[8,3],b[8,3],axis[3];
    output Real test[4];
  protected
    Real norm2,n[3],p[8],q[8],forward,backward;
  algorithm
    norm2:=axis*axis;
    test:={-1e3,0,0,0};
    if norm2>1e-16 then
      n:=axis/sqrt(norm2);
      p:=a*n;
      q:=b*n;
      forward:=min(p)-max(q);
      backward:=min(q)-max(p);
      test:=if forward>=backward then cat(1,{forward},n) else cat(1,{backward},-n);
    end if;
  end vertexAxisGap;

  function hexahedronGap "Separating axis test for convex hexahedra with paired faces"
    input Real a[8,3](each unit="m"),b[8,3](each unit="m");
    input Integer faces[12,3];
    output Real best[4] "Signed axis gap in metres, then the three normal components";
  protected
    constant Integer edges[12,2]=[1,2;1,3;1,5;2,4;2,6;3,4;3,7;4,8;5,6;5,7;6,8;7,8];
    Real test[4],edge[3],vertices[8,3];
    Integer k;
  algorithm
    best:={-1e3,0,0,0};
    for body in 1:2 loop
      vertices:=if body==1 then a else b;
      // The two triangles of each face share one separating plane.
      for i in 1:6 loop
        k:=2*i-1;
        test:=vertexAxisGap(a,b,cross(vertices[faces[k,2],:]-vertices[faces[k,1],:],
          vertices[faces[k,3],:]-vertices[faces[k,1],:]));
        if test[1]>best[1] then
          best:=test;
        end if;
        if best[1]>=0 then
          return;
        end if;
      end for;
    end for;
    for i in 1:12 loop
      edge:=a[edges[i,2],:]-a[edges[i,1],:];
      for j in 1:12 loop
        test:=vertexAxisGap(a,b,cross(edge,b[edges[j,2],:]-b[edges[j,1],:]));
        if test[1]>best[1] then
          best:=test;
        end if;
        if best[1]>=0 then
          return;
        end if;
      end for;
    end for;
    annotation(Documentation(info="<html><p>Tests face normals and crosses of pairs of edges. The eight vertices use box-corner order, with six consecutive pairs of face triangles. This uses the separating-axis construction described for oriented boxes in Gottschalk, Lin and Manocha (1996), <a href=\"https://doi.org/10.1145/237170.237244\">OBBTree</a>, section 5. The vertex-projection variant also admits convex hexahedra whose quad faces are planar.</p></html>"));
  end hexahedronGap;

  function meanSupportPoint "Average of the vertices on the supporting face, continuous as the direction turns"
    input Real vertices[8,3],direction[3];
    input Real width(unit="m")=1e-3 "Depth below the support plane at which a vertex's weight reaches zero";
    output Real point[3];
  protected
    Real projection[8],support,weight[8];
  algorithm
    assert(width>0,"The support blending width must be positive");
    projection:=vertices*direction;
    support:=max(projection);
    for i in 1:8 loop
      weight[i]:=max(0,1-(support-projection[i])/width)^2;
    end for;
    point:=transpose(vertices)*weight/sum(weight);
    annotation(Documentation(info="<html><p>Vertices on the support plane have weight one, and a vertex's weight falls smoothly to zero at
<code>width</code> below it. An exactly tied face, edge or vertex gives its centroid, and the point moves continuously as the
direction turns instead of jumping when a near tie forms or breaks. A contact point that jumps is a jump in the contact moment,
which an adaptive integrator can only follow with very small steps.</p></html>"));
  end meanSupportPoint;

  function closestSegmentPoint "Closest point on a finite line segment"
    input Real p[3],a[3],b[3];
    output Real closest[3];
  protected Real edge[3],u;
  algorithm
    edge:=b-a;
    u:=min(1,max(0,(p-a)*edge/max(1e-12,edge*edge)));
    closest:=a+u*edge;
  end closestSegmentPoint;

  function triangleUnitNormal "Unit normal of a triangle, or zero for a degenerate face"
    input Real triangle[3,3];
    output Real normal[3];
  protected
    Real edgeA[3],edgeB[3],scale,length;
  algorithm
    edgeA:=triangle[2,:]-triangle[1,:];
    edgeB:=triangle[3,:]-triangle[1,:];
    scale:=max(max(abs(edgeA)),max(abs(edgeB)));
    normal:=if scale>0 then cross(edgeA/scale,edgeB/scale) else zeros(3);
    length:=witnessLength(normal);
    normal:=if length>0 then normal/length else zeros(3);
  end triangleUnitNormal;

  function closestSegmentTriangle "Closest witnesses on a finite segment and a two-sided triangle"
    input Real startPoint[3](each unit="m"),endPoint[3](each unit="m") "Segment endpoints in a common Cartesian frame";
    input Real triangle[3,3](each unit="m") "Triangle vertices as rows in the same frame";
    input Real normal[3]=triangleUnitNormal(triangle) "Precomputed unit face normal, or zero for a degenerate face";
    output Real nearest[2,3](each unit="m") "Witness on segment, then witness on triangle";
  algorithm
    nearest:=segmentTriangleOnPlane(startPoint,endPoint,triangle,normal);
    annotation(Documentation(info="<html><p>A segment crossing the triangle returns the same point on both shapes. Otherwise the candidates are the endpoints projected onto the face and the nearest pairs on its three edges. Collinear or repeated triangle vertices reduce to the triangle edges. Any minimizing pair can be returned when the minimum is attained at multiple points.</p></html>"));
  end closestSegmentTriangle;

  function closestTriangleTriangle "Closest witnesses on two two-sided triangles"
    input Real a[3,3](each unit="m"),b[3,3](each unit="m") "Triangle vertices as rows in a common Cartesian frame";
    input Real normalA[3]=triangleUnitNormal(a), normalB[3]=triangleUnitNormal(b) "Optional precomputed normals";
    output Real nearest[2,3](each unit="m") "Witness on a, then witness on b";
  protected
    Real candidate[2,3],distance,best;
    Integer next;
  algorithm
    nearest:={a[1,:],b[1,:]};
    best:=witnessLength(a[1,:]-b[1,:]);
    for edge in 1:3 loop
      next:=1+mod(edge,3);
      if best==0 then return;end if;
      candidate:=segmentTriangleOnPlane(a[edge,:],a[next,:],b,normalB);
      distance:=witnessLength(candidate[1,:]-candidate[2,:]);
      if distance<best then nearest:=candidate;best:=distance;end if;
      if best==0 then return;end if;
      candidate:=segmentTriangleOnPlane(b[edge,:],b[next,:],a,normalA);
      distance:=witnessLength(candidate[1,:]-candidate[2,:]);
      if distance<best then nearest:={candidate[2,:],candidate[1,:]};best:=distance;end if;
    end for;
    annotation(Documentation(info="<html><p>Finds the nearest pair by querying each triangle edge against the other triangle. Handles crossing and coplanar overlaps as well as degenerate triangles. Any minimizing pair can be returned when the minimum is attained at multiple points.</p></html>"));
  end closestTriangleTriangle;

  function canonicalAxis "Orient an undirected axis by its largest absolute component"
    input Real axis[3];
    output Real oriented[3];
  protected
    Integer dominant;
  algorithm
    dominant := if abs(axis[1])>=max(abs(axis[2]),abs(axis[3])) then 1
      elseif abs(axis[2])>=abs(axis[3]) then 2 else 3;
    oriented := if axis[dominant]<0 then -axis else axis;
  end canonicalAxis;

  function coincidentContactNormal "Deterministic side selection for coincident two-sided witnesses"
    input Real axis[3], centreDifference[3], originDifference[3], relativeVelocity[3];
    output Real normal[3];
  protected
    Real n[3], side, length;
  algorithm
    n := canonicalAxis(axis);
    length := witnessLength(n);
    n := if length>0 then n/length else {0,0,1};
    side := n*centreDifference;
    if abs(side)<1e-8 then side:=n*originDifference; end if;
    if abs(side)<1e-8 then side:=-n*relativeVelocity; end if;
    if abs(side)<1e-8 then
      side := if abs(originDifference[1])>1e-8 then originDifference[1]
        elseif abs(originDifference[2])>1e-8 then originDifference[2] else originDifference[3];
    end if;
    normal := if side>=0 then n else -n;
  end coincidentContactNormal;

  function roundedWitnessContact "Contact point of two closest witnesses inflated by radii"
    input Real nearest[2,3], radiusA, radiusB;
    input Real axis[3], centreDifference[3], originDifference[3], relativeVelocity[3];
    output ContactPoint point "Both witness arms relative to the common frame origin";
  protected
    Real delta[3], distance, normal[3];
  algorithm
    delta := nearest[1,:]-nearest[2,:];
    distance := witnessLength(delta);
    normal := if distance>1e-8 then delta/distance
      else coincidentContactNormal(axis,centreDifference,originDifference,relativeVelocity);
    point := ContactPoint(distance-radiusA-radiusB,normal,
      nearest[1,:]-radiusA*normal,nearest[2,:]+radiusB*normal);
  end roundedWitnessContact;

  function insideTriangleMesh "Ray parity through a watertight triangle mesh"
    input Real p[3],vertices[:,3];
    input Integer faces[:,3];
    output Boolean inside;
  protected
    Real a[3],b[3],c[3],y,z,det,u,v;
  algorithm
    inside:=false;
    y:=p[2]+1e-8;z:=p[3]+1.4142e-8;
    for i in 1:size(faces,1) loop
      a:=vertices[faces[i,1],:];b:=vertices[faces[i,2],:];c:=vertices[faces[i,3],:];
      if max(a[1],max(b[1],c[1]))>p[1] and y>=min(a[2],min(b[2],c[2])) and y<=max(a[2],max(b[2],c[2]))
        and z>=min(a[3],min(b[3],c[3])) and z<=max(a[3],max(b[3],c[3])) then
        b:=b-a;c:=c-a;
        det:=b[2]*c[3]-b[3]*c[2];
        if abs(det)>1e-12 then
          u:=((y-a[2])*c[3]-(z-a[3])*c[2])/det;
          v:=(b[2]*(z-a[3])-b[3]*(y-a[2]))/det;
          if u>=0 and v>=0 and u+v<1 and a[1]+u*b[1]+v*c[1]>p[1] then
            inside:=not inside;
          end if;
        end if;
      end if;
    end for;
    annotation(Documentation(info="<html><p>Counts parity along a fixed positive-x ray. A small transverse offset avoids exact edge hits. Triangle intersections use projected barycentric coordinates. For the underlying ray-triangle query see Ericson, <a href=\"https://realtimecollisiondetection.net/books/rtcd/toc/index.html\">Real-Time Collision Detection</a>, section 5.3.</p></html>"));
  end insideTriangleMesh;

  function triangleMeshGap "Signed distance and normal at the nearest triangle"
    input Real p[3],vertices[:,3];
    input Integer faces[:,3];
    input Boolean twoSided=false;
    input Integer firstFace=1,lastFace=size(faces,1),firstCap=size(faces,1)+1;
    output Real result[4];
  protected
    Real a[3],b[3],c[3],n[3],q[3],edge[3],delta[3],gap,best,d2,sgn,normal[3];
  algorithm
    best:=1e6;sgn:=1;normal:={0,0,1};
    for i in 1:size(faces,1) loop
      if (i>=firstFace and i<=lastFace) or i>=firstCap then
        a:=vertices[faces[i,1],:];b:=vertices[faces[i,2],:];c:=vertices[faces[i,3],:];
        gap:=max(0,max(min(a[1],min(b[1],c[1]))-p[1],p[1]-max(a[1],max(b[1],c[1]))));
        if gap*gap<best then
          n:=cross(b-a,c-a);
          n:=n/sqrt(max(1e-12,n*n));
          gap:=(p-a)*n;
          q:=p-gap*n;
          if cross(b-a,q-a)*n<0 or cross(c-b,q-b)*n<0 or cross(a-c,q-c)*n<0 then
            q:=closestSegmentPoint(p,a,b);
            edge:=closestSegmentPoint(p,b,c);
            if (p-edge)*(p-edge)<(p-q)*(p-q) then q:=edge;end if;
            edge:=closestSegmentPoint(p,c,a);
            if (p-edge)*(p-edge)<(p-q)*(p-q) then q:=edge;end if;
          end if;
          delta:=p-q;d2:=delta*delta;
          if d2<best then
            best:=d2;sgn:=if twoSided or gap>=0 then 1 else -1;
            normal:=if d2>1e-10 then sgn*delta/sqrt(d2) else n;
          end if;
        end if;
      end if;
    end for;
    result:=cat(1,{sgn*sqrt(best)},normal);
    annotation(Documentation(info="<html><p>Projects the point onto each candidate triangle plane and tests its three segments if the projection lies outside the face. Ericson describes the primitive closest-point problems in <a href=\"https://realtimecollisiondetection.net/books/rtcd/toc/index.html\">Real-Time Collision Detection</a>, sections 5.1.2 and 5.1.5. The signed result uses the nearest face side. Use <a href=\"modelica://Rumoca.Collision.insideTriangleMesh\">insideTriangleMesh</a> for closed-shell membership.</p></html>"));
  end triangleMeshGap;

protected
  function witnessLength
    input Real v[3];
    output Real length;
  protected
    Real scale,unitScale[3];
  algorithm
    scale:=max(abs(v));
    unitScale:=if scale>0 then v/scale else zeros(3);
    length:=scale*sqrt(unitScale*unitScale);
  end witnessLength;

  function insideTriangleFace
    input Real point[3],triangle[3,3],normal[3];
    output Boolean inside;
  protected
    Real edge[3],offset[3],scale;
  algorithm
    inside:=true;
    for i in 1:3 loop
      edge:=triangle[1+mod(i,3),:]-triangle[i,:];
      offset:=point-triangle[i,:];
      scale:=max(max(abs(edge)),max(abs(offset)));
      if scale>0 then
        inside:=inside and cross(edge/scale,offset/scale)*normal>=0;
      end if;
    end for;
  end insideTriangleFace;

  function segmentTriangleOnPlane
    input Real a[3],b[3],triangle[3,3],normal[3];
    output Real nearest[2,3];
  protected
    Real heights[2],heightScale,ratio,point[3],projection[3],best,distance;
    Real direction[3],edgeDirection[3],axis[3],edgeAxis[3],length,edgeLength;
    Integer next;
    ContactPoint edgeContact;
  algorithm
    nearest:={a,triangle[1,:]};
    best:=witnessLength(a-triangle[1,:]);
    if normal*normal>.5 then
      heights:={(a-triangle[1,:])*normal,(b-triangle[1,:])*normal};
      if min(heights)<=0 and max(heights)>=0 and heights[1]<>heights[2] then
        heightScale:=max(abs(heights));
        ratio:=(heights[1]/heightScale)/(heights[1]/heightScale-heights[2]/heightScale);
        point:=a+ratio*(b-a);
        if insideTriangleFace(point,triangle,normal) then
          nearest:={point,point};
          return;
        end if;
      end if;
      for terminal in 1:2 loop
        point:=if terminal==1 then a else b;
        projection:=point-heights[terminal]*normal;
        distance:=abs(heights[terminal]);
        if distance<best and insideTriangleFace(projection,triangle,normal) then
          nearest:={point,projection};
          best:=distance;
        end if;
      end for;
    end if;
    direction:=b-a;
    length:=witnessLength(direction);
    axis:=if length>0 then direction/length else {1,0,0};
    for i in 1:3 loop
      if best==0 then return;end if;
      next:=1+mod(i,3);
      edgeDirection:=triangle[next,:]-triangle[i,:];
      edgeLength:=witnessLength(edgeDirection);
      edgeAxis:=if edgeLength>0 then edgeDirection/edgeLength else {1,0,0};
      edgeContact:=capsuleCapsule(a,direction/2,axis,length/2,0,
        triangle[i,:],edgeDirection/2,edgeAxis,edgeLength/2,0);
      if edgeContact.gap<best then
        nearest:={a+edgeContact.armA,triangle[i,:]+edgeContact.armB};
        best:=edgeContact.gap;
      end if;
    end for;
  end segmentTriangleOnPlane;

public
  constant Real dampingSmoothing = 0.05
    "Smoothing width of the Hunt-Crossley damping factor (the value Contact.groundWrench uses)";

  constant Real clearMargin = 50
    "A point whose gap is at least this many smoothing lengths carries exactly no force (the margin Contact.groundWrench uses)";

  record Material "Parameters of the contact force law for one material"
    Real k(unit = "N/m") = 1e5 "Contact stiffness";
    Real d(unit = "s/m") = 0.5 "Hunt-Crossley damping";
    Real mu = 0.8 "Friction coefficient";
    Real eps(unit = "m") = 1e-4 "Penetration smoothing";
    Real v_eps(unit = "m/s") = 0.01 "Friction regularization speed";
  end Material;

  function contactSoftplus "Smooth max(x, 0) with transition width s; overflow-safe"
    input Real x;
    input Real s;
    output Real y;
  algorithm
    if x > 0 then
      y := x + s * log(1 + exp(-x / s));
    else
      y := s * log(1 + exp(x / s));
    end if;
  end contactSoftplus;

  function forceAtGap "Contact force in the world frame from a signed gap and unit normal"
    input Real gap(unit="m");
    input Real n[3];
    input Real v[3](each unit="m/s");
    input Real k(unit="N/m"), d(unit="s/m"), mu, eps(unit="m"), v_eps(unit="m/s");
    output Real f[3](each unit="N");
  protected
    Real vn(unit="m/s"), vt[3](each unit="m/s"), fn(unit="N"), speed(unit="m/s");
  algorithm
    if gap < clearMargin * eps then
      vn := v * n;
      vt := v - vn * n;
      fn := k * contactSoftplus(-gap, eps) * contactSoftplus(1 - d * vn, dampingSmoothing);
      speed := sqrt(vt * vt + v_eps ^ 2);
      f := fn * n - mu * fn * vt / speed;
    else
      f := zeros(3);
    end if;
  end forceAtGap;

  function contactForce "Force on shape a at its witness point: Hunt-Crossley normal force and regularized Coulomb friction"
    input ContactPoint point "The contact point";
    input Real v[3](each unit = "m/s") "Velocity of shape a's witness point relative to shape b's, world frame";
    input Material material "Material of the pair";
    output Real f[3](each unit = "N") "Force on shape a, world frame; shape b receives its opposite";
  algorithm
    f := forceAtGap(point.gap, point.n, v, material.k, material.d, material.mu, material.eps, material.v_eps);
    annotation(Documentation(info="<html><p>The normal load uses a regularized linear-penetration form of the impact model described by Hunt and Crossley (1975), <a href=\"https://doi.org/10.1115/1.3423596\">Coefficient of Restitution Interpreted as Damping in Vibroimpact</a>. Tangential friction is regularized by the slip-speed scale in the material.</p></html>"));
  end contactForce;

  function midpoint "Mean of two numbers: exactly x for two equal numbers x, the same in either order, and finite for finite numbers"
    input Real x "One number";
    input Real y "The other number";
    output Real m "Their mean";
  algorithm
    // Numbers of one sign: half their difference added to the smaller, which cannot overflow and adds
    // exactly zero to equal numbers. Numbers of opposite signs: half their sum, which cannot overflow.
    m := if (x < 0) == (y < 0) then min(x, y) + (max(x, y) - min(x, y)) / 2 else (x + y) / 2;
  end midpoint;

  function pairMaterial "Material of a contact between a shape of material a and a shape of material b"
    input Material a "Material of one shape";
    input Material b "Material of the other shape";
    output Material pair "Mean of the law parameters, larger friction coefficient";
  algorithm
    // A choice of this library: the mean of the law's parameters and the larger friction coefficient.
    // It is modelled on MuJoCo's default for two geometries of equal priority, which mixes the fields of
    // its own solver with equal weights and takes the larger friction; those are not this law's
    // parameters, so this is an analogy and no matched physics is claimed. Two shapes of one material
    // keep exactly that material, whatever its values (midpoint).
    pair := Material(k = midpoint(a.k, b.k), d = midpoint(a.d, b.d), mu = max(a.mu, b.mu), eps = midpoint(a.eps, b.eps),
      v_eps = midpoint(a.v_eps, b.v_eps));
  end pairMaterial;

  function pairWrenches "The balanced wrenches of one contact point on the two frames that own its shapes"
    input ContactPoint point "A contact point of a shape a with a shape b";
    input Real vA[3](each unit = "m/s") "Velocity of the origin of the frame that owns a, world frame";
    input Real wA[3](each unit = "rad/s") "Angular velocity of that frame, resolved in the world frame";
    input Real vB[3](each unit = "m/s") "Velocity of the origin of the frame that owns b, world frame";
    input Real wB[3](each unit = "rad/s") "Angular velocity of that frame, resolved in the world frame";
    input Material material "Material of the pair";
    output Real fA[3](each unit = "N") "Force on a, world frame";
    output Real tauA[3](each unit = "N.m") "Torque on a about the origin of its frame, world frame";
    output Real fB[3](each unit = "N") "Force on b, world frame";
    output Real tauB[3](each unit = "N.m") "Torque on b about the origin of its frame, world frame";
  protected
    Real pA[3](each unit = "m") "The point both forces act at, relative to the origin of a's frame";
    Real pB[3](each unit = "m") "The same point relative to the origin of b's frame";
  algorithm
    // Both forces act at one point, midway between the witness points. Acting at the two witness
    // points instead would leave the moment of a friction force over the gap between them unbalanced.
    pA := point.armA - 0.5 * point.gap * point.n;
    pB := point.armB + 0.5 * point.gap * point.n;
    (fA,tauA,fB,tauB) := wrenchesAtPoint(point, pA, pB, vA, wA, vB, wB, material);
  end pairWrenches;

  function wrenchesAtPoint "Both forces act at one point, expressed relative to each frame origin"
    input ContactPoint point;
    input Real pA[3](each unit="m"), pB[3](each unit="m");
    input Real vA[3], wA[3], vB[3], wB[3];
    input Material material;
    output Real fA[3], tauA[3], fB[3], tauB[3];
  algorithm
    fA := contactForce(point, (vA + cross(wA, pA)) - (vB + cross(wB, pB)), material);
    tauA := cross(pA, fA);
    fB := -fA;
    tauB := cross(pB, fB);
  end wrenchesAtPoint;

  function regularizedSlidingForce "Normal load and isotropic regularized Coulomb friction"
    input Real normal[3], slip[3], normalLoad, friction, regularizationSpeed;
    output Real force[3];
  algorithm
    force := normalLoad*(normal-friction*slip/sqrt(regularizationSpeed^2+slip*slip));
  end regularizedSlidingForce;

  function predictedLinearContact "Bounded linear compliant load at the midpoint of two witnesses"
    input ContactPoint point "Both witnesses expressed relative to frame A in common axes";
    input Real relativeOrigin[3] "Origin of frame B relative to frame A";
    input Real velocityA[3], velocityB[3], spinA[3], spinB[3], stepSize;
    input Real stiffness, damping, friction, regularizationSpeed;
    input Real maxDepth, maxPrediction, dampingDepth;
    output Real wrench[6] "Force on A and moment about origin A";
    output Real normalLoad;
  protected
    Real lever[3], v[3], rate, depth, force[3], slip[3];
  algorithm
    lever := (point.armA+point.armB)/2;
    v := velocityA+cross(spinA,lever)-velocityB-cross(spinB,lever-relativeOrigin);
    rate := v*point.n;
    depth := min(maxDepth,max(0,-point.gap+min(maxPrediction,stepSize*max(0,-rate))));
    normalLoad := max(0,stiffness*depth-damping*min(1,depth/dampingDepth)*rate);
    slip := v-rate*point.n;
    force := regularizedSlidingForce(point.n,slip,normalLoad,friction,regularizationSpeed);
    wrench := cat(1,force,cross(lever,force));
    annotation(Documentation(info="<html><p>Predicts normal closing distance over one fixed step and clips it to a caller-supplied limit. Predictive depth is evaluated only at the input witnesses. This function does not search time of impact.</p></html>"));
  end predictedLinearContact;

  function boundedRecoveryLoad "Additional normal load to separate a pair with confirmed deep overlap"
    input Real depth, separationSpeed, existingLoad;
    input Real allowance, speedPerDepth, maxSpeed, velocityGain, maxLoad, rampDepth;
    output Real added;
  protected
    Real excess, target, load;
  algorithm
    excess := max(0,depth-allowance);
    target := min(maxSpeed,speedPerDepth*excess);
    load := min(maxLoad,max(0,velocityGain*(target-separationSpeed)))*min(1,excess/rampDepth);
    added := if load>0 then max(0,load-existingLoad) else 0;
    annotation(Documentation(info="<html><p>Applies a bounded velocity feedback after a geometric overlap test. Supply an antisymmetric normal and apply equal forces at one shared point when both bodies are dynamic. Requires positive ramp depth. Use in addition to the ordinary contact response, without changing poses or velocities directly.</p></html>"));
  end boundedRecoveryLoad;

  function materialRow "One row of a scene's material table as a Material"
    input Integer row "The row";
    input Real k[:](each unit = "N/m") "Contact stiffness of each material";
    input Real d[size(k, 1)](each unit = "s/m") "Hunt-Crossley damping of each material";
    input Real mu[size(k, 1)] "Friction coefficient of each material";
    input Real eps[size(k, 1)](each unit = "m") "Penetration smoothing of each material";
    input Real v_eps[size(k, 1)](each unit = "m/s") "Friction regularization speed of each material";
    output Material material "The material of that row";
  algorithm
    material := Material(k = k[row], d = d[row], mu = mu[row], eps = eps[row], v_eps = v_eps[row]);
  end materialRow;

  function finitePairWrenches "Resolve a finite shape pair, including multi-point box contacts"
    input ShapeKind kindA,kindB;
    input Real originA[3],originB[3],centreA[3],centreB[3];
    input Real worldToA[3,3],worldToB[3,3],dimensionsA[3],dimensionsB[3];
    input Real vA[3],vB[3],wA[3],wB[3];
    input Material material;
    output Real forceA[3],torqueA[3],forceB[3],torqueB[3];
  protected
    ContactPoint point;
  algorithm
    if kindA==ShapeKind.Box and kindB==ShapeKind.Box then
      (forceA,torqueA,forceB,torqueB):=BoxManifold.wrenches(
        originA,originB,centreA,centreB,worldToA,worldToB,dimensionsA,dimensionsB,
        vA,vB,wA,wB,material);
    else
      point:=shapePair(kindA,originA,centreA,worldToA,dimensionsA,kindB,originB,centreB,worldToB,dimensionsB);
      (forceA,torqueA,forceB,torqueB):=pairWrenches(point,vA,wA,vB,wB,material);
    end if;
  end finitePairWrenches;

  function bodiesWrench "Balanced forces and torques on two bodies from the contacts between their shapes"
    input Real r0A[3](each unit = "m") "Origin of body a's frame, world frame";
    input Real TA[3, 3] "World-to-frame rotation of body a";
    input Real wA[3](each unit = "rad/s") "Angular velocity of body a, resolved in its frame";
    input Real v0A[3](each unit = "m/s") "Velocity of the origin of body a's frame, world frame";
    input ShapeKind kindA[:] "Kind of each shape of body a";
    input Real rA[size(kindA, 1), 3](each unit = "m") "Origin of each shape of a, body frame";
    input Real shapeTA[size(kindA, 1), 3, 3] "Rotation from a's body frame to each shape's frame";
    input Real sizeA[size(kindA, 1), 3](each unit = "m") "Dimensions of each shape of a";
    input Integer materialA[size(kindA, 1)] "Material row of each shape of a";
    input Integer groupA[size(kindA, 1)] "Collision group of each shape of a";
    input Real r0B[3](each unit = "m") "Origin of body b's frame, world frame";
    input Real TB[3, 3] "World-to-frame rotation of body b";
    input Real wB[3](each unit = "rad/s") "Angular velocity of body b, resolved in its frame";
    input Real v0B[3](each unit = "m/s") "Velocity of the origin of body b's frame, world frame";
    input ShapeKind kindB[:] "Kind of each shape of body b";
    input Real rB[size(kindB, 1), 3](each unit = "m") "Origin of each shape of b, body frame";
    input Real shapeTB[size(kindB, 1), 3, 3] "Rotation from b's body frame to each shape's frame";
    input Real sizeB[size(kindB, 1), 3](each unit = "m") "Dimensions of each shape of b";
    input Integer materialB[size(kindB, 1)] "Material row of each shape of b";
    input Integer groupB[size(kindB, 1)] "Collision group of each shape of b";
    input Real k[:](each unit = "N/m") "Contact stiffness of each material";
    input Real d[size(k, 1)](each unit = "s/m") "Hunt-Crossley damping of each material";
    input Real mu[size(k, 1)] "Friction coefficient of each material";
    input Real eps[size(k, 1)](each unit = "m") "Penetration smoothing of each material";
    input Real v_eps[size(k, 1)](each unit = "m/s") "Friction regularization speed of each material";
    input Boolean collides[:, :] "Groups that may touch";
    output Real fA[3](each unit = "N") "Force on body a, world frame";
    output Real tauA[3](each unit = "N.m") "Torque on body a about r0A, world frame";
    output Real fB[3](each unit = "N") "Force on body b, world frame: the opposite of fA";
    output Real tauB[3](each unit = "N.m") "Torque on body b about r0B, world frame";
  protected
    Real wAWorld[3](each unit = "rad/s") "Angular velocity of body a, world frame";
    Real wBWorld[3](each unit = "rad/s") "Angular velocity of body b, world frame";
    Real fi[3](each unit = "N") "Force of one contact point on a";
    Real taui[3](each unit = "N.m") "Its torque on a";
    Real fj[3](each unit = "N") "Force of the same point on b";
    Real tauj[3](each unit = "N.m") "Its torque on b";
  algorithm
    fA := zeros(3);
    tauA := zeros(3);
    fB := zeros(3);
    tauB := zeros(3);
    wAWorld := transpose(TA) * wA;
    wBWorld := transpose(TB) * wB;
    for i in 1:size(kindA, 1) loop
      for j in 1:size(kindB, 1) loop
        if collides[groupA[i], groupB[j]] then
          (fi, taui, fj, tauj) := finitePairWrenches(kindA[i], kindB[j], r0A, r0B,
            transpose(TA) * rA[i, :], transpose(TB) * rB[j, :], shapeTA[i, :, :] * TA,
            shapeTB[j, :, :] * TB, sizeA[i, :], sizeB[j, :], v0A, v0B, wAWorld, wBWorld,
            pairMaterial(materialRow(materialA[i], k, d, mu, eps, v_eps), materialRow(materialB[j], k, d, mu, eps, v_eps)));
          fA := fA + fi;
          tauA := tauA + taui;
          fB := fB + fj;
          tauB := tauB + tauj;
        end if;
      end for;
    end for;
  end bodiesWrench;

  function sceneWrench "Force and torque on a body from its shapes against the static shapes of a scene"
    input Real r0[3](each unit = "m") "Origin of the body frame, world frame";
    input Real T[3, 3] "World-to-body-frame rotation";
    input Real w[3](each unit = "rad/s") "Angular velocity of the body, resolved in the body frame";
    input Real v0[3](each unit = "m/s") "Velocity of the body frame origin, world frame";
    input ShapeKind kind[:] "Kind of each shape of the body";
    input Real r[size(kind, 1), 3](each unit = "m") "Origin of each shape, body frame";
    input Real shapeT[size(kind, 1), 3, 3] "Rotation from the body frame to each shape's frame";
    input Real size[size(kind, 1), 3](each unit = "m") "Dimensions of each shape";
    input Integer material[size(kind, 1)] "Material row of each shape";
    input Integer group[size(kind, 1)] "Collision group of each shape";
    input ShapeKind staticKind[:] "Kind of each static shape";
    input Real staticR[size(staticKind, 1), 3](each unit = "m") "Origin of each static shape, world frame";
    input Real staticT[size(staticKind, 1), 3, 3] "Rotation from the world frame to each static shape's frame";
    input Integer staticMaterial[size(staticKind, 1)] "Material row of each static shape";
    input Integer staticGroup[size(staticKind, 1)] "Collision group of each static shape";
    input Real k[:](each unit = "N/m") "Contact stiffness of each material";
    input Real d[size(k, 1)](each unit = "s/m") "Hunt-Crossley damping of each material";
    input Real mu[size(k, 1)] "Friction coefficient of each material";
    input Real eps[size(k, 1)](each unit = "m") "Penetration smoothing of each material";
    input Real v_eps[size(k, 1)](each unit = "m/s") "Friction regularization speed of each material";
    input Boolean collides[:, :] "Groups that may touch";
    output Real f[3](each unit = "N") "Force on the body, world frame";
    output Real tau[3](each unit = "N.m") "Torque on the body about r0, world frame";
  protected
    ContactPoint point "One contact point of the pair at hand";
    Material own "Material of the body's shape at hand";
    Integer count "Number of spheres that stand for the shape at hand";
    Real centre[8, 3](each unit = "m") "Their centres, body frame";
    Real radius(unit = "m") "Their radius";
    Real arm[3](each unit = "m") "A sphere centre relative to r0, resolved in the world frame";
    Real v[3](each unit = "m/s") "Velocity of the body's witness point, world frame";
    Real fi[3](each unit = "N") "Force of one contact point";
  algorithm
    f := zeros(3);
    tau := zeros(3);
    for i in 1:size(kind, 1) loop
      (count, centre, radius) := planeSpheres(kind[i], r[i, :], shapeT[i, :, :], size[i, :]);
      own := materialRow(material[i], k, d, mu, eps, v_eps);
      for j in 1:size(staticKind, 1) loop
        if collides[group[i], staticGroup[j]] then
          assert(count > 0 and staticKind[j] == ShapeKind.Plane,
            "Collision.sceneWrench supports a sphere, capsule or box of a body against a plane of the world; other pairs are not implemented yet");
          // Every shape has at most eight spheres; the rows after count are not contacts.
          for p in 1:8 loop
            if p <= count then
              arm := transpose(T) * centre[p, :];
              // The plane's normal is the z axis of its shape frame: the third row of its rotation.
              point := planeSphere(staticR[j, :], staticT[j, 3, :], r0, arm, radius);
              v := v0 + cross(transpose(T) * w, point.armA);
              fi := contactForce(point, v, pairMaterial(own, materialRow(staticMaterial[j], k, d, mu, eps, v_eps)));
              f := f + fi;
              tau := tau + cross(point.armA, fi);
            end if;
          end for;
        end if;
      end for;
    end for;
  end sceneWrench;

  function shapeRadius "Enclosing sphere radius of a finite collision shape"
    input ShapeKind kind;
    input Real dimensions[3](each unit="m");
    output Real radius(unit="m");
  algorithm
    radius:=if kind==ShapeKind.Sphere then dimensions[1]
      elseif kind==ShapeKind.Capsule then dimensions[1]+dimensions[2]
      elseif kind==ShapeKind.Box then sqrt(dimensions*dimensions) else 0;
  end shapeRadius;

  function boundedPairWrenches "Conservatively reject a separated pair before evaluating its contact geometry"
    input ShapeKind kindA,kindB;
    input Real originA[3],originB[3],centreA[3],centreB[3];
    input Real worldToA[3,3],worldToB[3,3],dimensionsA[3],dimensionsB[3];
    input Real radiusA,radiusB,vA[3],vB[3],wA[3],wB[3];
    input Material material;
    output Real forceA[3],torqueA[3],forceB[3],torqueB[3];
    output Boolean evaluated "The pair needed a narrow phase query";
  protected
    Real delta[3],margin,centres[8,3],sampleRadius;
    Real fa[3],ta[3],fb[3],tb[3];
    Integer samples;
    ContactPoint point;
  algorithm
    forceA:=zeros(3);torqueA:=zeros(3);forceB:=zeros(3);torqueB:=zeros(3);
    evaluated:=false;
    assert(kindA<>ShapeKind.Plane and maxPoints[kindA,kindB]>0,
      "WorldContacts requires a supported finite pair or a finite shape against a static plane");
    delta:=(originA-originB)+(centreA-centreB);
    margin:=clearMargin*material.eps;
    if kindB==ShapeKind.Plane then
      if delta*worldToB[3,:]<=radiusA+margin then
        evaluated:=true;
        (samples,centres,sampleRadius):=planeSpheres(kindA,centreA,worldToA,dimensionsA);
        for sample in 1:8 loop
          if sample<=samples then
            point:=planeSphere(originB+centreB,worldToB[3,:],originA,centres[sample,:],sampleRadius);
            // The finite shape rolls on its support point even under compression.
            (fa,ta,fb,tb):=wrenchesAtPoint(point,point.armA,(originA-originB)+point.armA,
              vA,wA,vB,wB,material);
            forceA:=forceA+fa;torqueA:=torqueA+ta;forceB:=forceB+fb;torqueB:=torqueB+tb;
          end if;
        end for;
      end if;
    elseif sphereBoundsOverlap(delta,radiusA,zeros(3),radiusB+margin) then
      evaluated:=true;
      (forceA,torqueA,forceB,torqueB):=finitePairWrenches(kindA,kindB,originA,originB,centreA,centreB,
        worldToA,worldToB,dimensionsA,dimensionsB,vA,vB,wA,wB,material);
    end if;
  end boundedPairWrenches;

  function accumulateShape "Add the remaining allowed pairs for one shape in world order"
    input Real origin[:,3] "Body origins in world axes";
    input Real velocity[size(origin,1),3],angularVelocity[size(origin,1),3] "Origin and angular velocities in world axes";
    input ShapeKind kind[:];
    input Integer owner[size(kind,1)] "One-based body frame index for each shape";
    input Real dimensions[size(kind,1),3];
    input Integer material[size(kind,1)],group[size(kind,1)];
    input ShapeKind staticKind[:];
    input Real staticR[size(staticKind,1),3],staticT[size(staticKind,1),3,3],staticSize[size(staticKind,1),3];
    input Integer staticMaterial[size(staticKind,1)],staticGroup[size(staticKind,1)];
    input Real k[:],d[size(k,1)],mu[size(k,1)],eps[size(k,1)],v_eps[size(k,1)];
    input Boolean collides[:,:] "Symmetric shape group mask";
    input Boolean bodyPairs[:,:] "Empty or one symmetric row per owner";
    input Integer i "The first shape in every pair in this row";
    input Real centre[size(kind,1),3],worldToShape[size(kind,1),3,3],radius[size(kind,1)],staticRadius[size(staticKind,1)];
    input Real incomingForce[size(origin,1),3],incomingTorque[size(origin,1),3],incomingPairs;
    input Real supportVelocity[size(staticKind,1),3] "Velocity of each fixed or prescribed support";
    output Real force[size(origin,1),3],torque[size(origin,1),3] "World-frame forces and torques about each origin";
    output Real evaluatedPairs "Number of mask-eligible shape pairs surviving the broad phase, a diagnostic that creates no events";
  protected
    Real fa[3],ta[3],fb[3],tb[3];
    Integer a,b;
    Boolean evaluated;
    Material pair;
  algorithm
    force:=incomingForce;
    torque:=incomingTorque;
    evaluatedPairs:=incomingPairs;
    a:=owner[i];
    for j in 1:size(kind,1) loop
      b:=owner[j];
      if j>i and a<>b and (if size(bodyPairs,1)==0 then true else bodyPairs[a,b]) and collides[group[i],group[j]] then
        pair:=pairMaterial(materialRow(material[i],k,d,mu,eps,v_eps),materialRow(material[j],k,d,mu,eps,v_eps));
        (fa,ta,fb,tb,evaluated):=boundedPairWrenches(kind[i],kind[j],origin[a,:],origin[b,:],centre[i,:],centre[j,:],
          worldToShape[i,:,:],worldToShape[j,:,:],dimensions[i,:],dimensions[j,:],radius[i],radius[j],
          velocity[a,:],velocity[b,:],angularVelocity[a,:],angularVelocity[b,:],pair);
        force[a,:]:=force[a,:]+fa;torque[a,:]:=torque[a,:]+ta;
        force[b,:]:=force[b,:]+fb;torque[b,:]:=torque[b,:]+tb;
        evaluatedPairs:=evaluatedPairs+(if evaluated then 1 else 0);
      end if;
    end for;
    for j in 1:size(staticKind,1) loop
      if collides[group[i],staticGroup[j]] then
        pair:=pairMaterial(materialRow(material[i],k,d,mu,eps,v_eps),materialRow(staticMaterial[j],k,d,mu,eps,v_eps));
        (fa,ta,fb,tb,evaluated):=boundedPairWrenches(kind[i],staticKind[j],origin[a,:],staticR[j,:],centre[i,:],zeros(3),
          worldToShape[i,:,:],staticT[j,:,:],dimensions[i,:],staticSize[j,:],radius[i],staticRadius[j],
          velocity[a,:],supportVelocity[j,:],angularVelocity[a,:],zeros(3),pair);
        force[a,:]:=force[a,:]+fa;torque[a,:]:=torque[a,:]+ta;
        evaluatedPairs:=evaluatedPairs+(if evaluated then 1 else 0);
      end if;
    end for;
  end accumulateShape;

  function worldWrenches "Evaluate each allowed pair once and accumulate world-frame wrenches on its owning bodies"
    input Real origin[:,3] "Body origins in world axes";
    input Real worldToBody[size(origin,1),9] "Rotation resolved row by row, world to each body";
    input Real velocity[size(origin,1),3],angularVelocity[size(origin,1),3] "Origin and angular velocities in world axes";
    input ShapeKind kind[:];
    input Integer owner[size(kind,1)] "One-based body frame index for each shape";
    input Real r[size(kind,1),3],bodyToShape[size(kind,1),3,3],dimensions[size(kind,1),3];
    input Integer material[size(kind,1)],group[size(kind,1)];
    input ShapeKind staticKind[:];
    input Real staticR[size(staticKind,1),3],staticT[size(staticKind,1),3,3],staticSize[size(staticKind,1),3];
    input Integer staticMaterial[size(staticKind,1)],staticGroup[size(staticKind,1)];
    input Real k[:],d[size(k,1)],mu[size(k,1)],eps[size(k,1)],v_eps[size(k,1)];
    input Boolean collides[:,:] "Symmetric shape group mask";
    input Boolean bodyPairs[:,:] "Empty or one symmetric row per owner";
    input Real supportVelocity[size(staticKind,1),3]=zeros(size(staticKind,1),3) "Linear velocity of each fixed or prescribed support in world axes";
    output Real force[size(origin,1),3],torque[size(origin,1),3] "World-frame forces and torques about each origin";
    output Real evaluatedPairs "Number of mask-eligible shape pairs surviving the broad phase, a diagnostic that creates no events";
  protected
    Real centre[size(kind,1),3],worldToShape[size(kind,1),3,3],radius[size(kind,1)],staticRadius[size(staticKind,1)];
    Real rotation[size(origin,1),3,3];
    Integer a;
  algorithm
    force:=zeros(size(origin,1),3);torque:=zeros(size(origin,1),3);evaluatedPairs:=0;
    for i in 1:size(origin,1) loop
      for row in 1:3 loop
        for column in 1:3 loop
          rotation[i,row,column]:=worldToBody[i,3*(row-1)+column];
        end for;
      end for;
    end for;
    for i in 1:size(kind,1) loop
      a:=owner[i];
      centre[i,:]:=transpose(rotation[a,:,:])*r[i,:];
      worldToShape[i,:,:]:=bodyToShape[i,:,:]*rotation[a,:,:];
      radius[i]:=shapeRadius(kind[i],dimensions[i,:]);
    end for;
    for i in 1:size(staticKind,1) loop
      staticRadius[i]:=shapeRadius(staticKind[i],staticSize[i,:]);
    end for;
    // A separate function gives every row the same dependency graph.
    // Carry the previous wrenches through it to retain the exact order of addition.
    for i in 1:size(kind,1) loop
      (force,torque,evaluatedPairs):=accumulateShape(origin,velocity,angularVelocity,
        kind,owner,dimensions,material,group,staticKind,staticR,staticT,staticSize,
        staticMaterial,staticGroup,k,d,mu,eps,v_eps,collides,bodyPairs,i,
        centre,worldToShape,radius,staticRadius,force,torque,evaluatedPairs,supportVelocity);
    end for;
  end worldWrenches;

  annotation(Documentation(info="<html><p>Computes signed gaps, normals and witness points from shape geometry in a common Cartesian frame. The package can be loaded independently of any dynamics library.</p><h4>Algorithm references</h4><ul><li>Candidate selection uses <a href=\"modelica://Rumoca.Collision.sphereBoundsOverlap\">bounding spheres</a> and <a href=\"modelica://Rumoca.Collision.aabbOverlap\">axis-aligned boxes</a>.</li><li>Convex witnesses use <a href=\"modelica://Rumoca.Collision.orientedBoxSupport\">oriented-box separating axes</a>, <a href=\"modelica://Rumoca.Collision.hexahedronGap\">hexahedron separating axes</a>, and <a href=\"modelica://Rumoca.Collision.triangleConvex\">Sutherland-Hodgman clipping</a>.</li><li>Mesh queries use <a href=\"modelica://Rumoca.Collision.triangleMeshGap\">nearest-triangle projection</a> and <a href=\"modelica://Rumoca.Collision.insideTriangleMesh\">ray parity</a>.</li><li>For the cited Hunt-Crossley contact law and regularized sliding friction, see <a href=\"modelica://Rumoca.Collision.contactForce\">Collision.contactForce</a>.</li></ul></html>"));
end Collision;
