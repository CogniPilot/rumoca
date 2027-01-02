within RumPakStd.Entities.Microduck;
package SelfContact "Compliant internal collisions for the island MicroDuck"
  function clamp
    input Real x;
    output Real y;
  algorithm
    y := min(1, max(0, x));
  end clamp;

  function segmentPoints
    "Closest centreline points of two capsules with nonzero shaft lengths"
    input Real a[6];
    input Real b[6];
    output Real p[3];
    output Real q[3];
  protected
    Real u[3];
    Real v[3];
    Real w[3];
    Real uu;
    Real uv;
    Real vv;
    Real uw;
    Real vw;
    Real denominator;
    Real s;
    Real t;
  algorithm
    u := a[4:6] - a[1:3];
    v := b[4:6] - b[1:3];
    w := a[1:3] - b[1:3];
    uu := u*u;
    uv := u*v;
    vv := v*v;
    uw := u*w;
    vw := v*w;
    denominator := uu*vv - uv^2;
    s := if denominator > 1e-8*uu*vv then clamp((uv*vw - uw*vv)/denominator) else 0;
    t := (uv*s + vw)/vv;
    if t < 0 then
      s := clamp(-uw/uu);
      t := 0;
    elseif t > 1 then
      s := clamp((uv - uw)/uu);
      t := 1;
    end if;
    p := a[1:3] + s*u;
    q := b[1:3] + t*v;
  end segmentPoints;

  function loads
    "Apply opposite forces at a common contact point so internal impulses conserve momentum"
    input Real shapes[:,7] "World capsule endpoints and radii";
    input Integer pairs[:,2] "Non-adjacent collision pairs";
    input Real origin[size(shapes,1),3];
    input Real velocity[size(shapes,1),3];
    input Real angularVelocity[size(shapes,1),3];
    input Real stiffness(unit="N/m");
    output Real wrench[size(shapes,1),6] "World force and torque about each origin";
    output Real status[3] "Contact count, peak compression in metres, peak load in newtons";
  protected
    Integer i;
    Integer j;
    Real a[7];
    Real b[7];
    Real p[3];
    Real q[3];
    Real separation[3];
    Real hint[3];
    Real normal[3];
    Real distance;
    Real limit;
    Real compression;
    Real contact[3];
    Real armA[3];
    Real armB[3];
    Real relativeVelocity[3];
    Real force[3];
    Real magnitude;
  algorithm
    wrench := zeros(size(shapes,1),6);
    status := zeros(3);
    for k in 1:size(pairs,1) loop
      i := pairs[k,1];
      j := pairs[k,2];
      a := shapes[i,:];
      b := shapes[j,:];
      limit := a[7] + b[7];
      // Cull with the capsules' axis-aligned extents before looking for contact.
      if max({min(a[m], a[m+3]) - max(b[m], b[m+3]) for m in 1:3}) < limit and
         max({min(b[m], b[m+3]) - max(a[m], a[m+3]) for m in 1:3}) < limit then
        (p, q) := segmentPoints(a[1:6], b[1:6]);
        separation := q - p;
        distance := sqrt(separation*separation);
        compression := limit - distance;
        if compression > 0 then
          // At a centreline intersection use opposing link centres to select a side.
          hint := (b[1:3] + b[4:6] - a[1:3] - a[4:6])/2;
          if distance > 1e-8 then
            normal := separation/distance;
          elseif hint*hint > 1e-16 then
            normal := hint/sqrt(hint*hint);
          else
            normal := {0,1,0};
          end if;
          contact := (p + q + (a[7] - b[7])*normal)/2;
          armA := contact - origin[i,:];
          armB := contact - origin[j,:];
          relativeVelocity := velocity[j,:] + cross(angularVelocity[j,:], armB) -
                              velocity[i,:] - cross(angularVelocity[i,:], armA);
          magnitude := stiffness*compression*max(0, min(3, 1 - 3*(relativeVelocity*normal)));
          force := magnitude*normal;
          wrench[i,1:3] := wrench[i,1:3] - force;
          wrench[j,1:3] := wrench[j,1:3] + force;
          wrench[i,4:6] := wrench[i,4:6] - cross(armA, force);
          wrench[j,4:6] := wrench[j,4:6] + cross(armB, force);
          status := {status[1] + 1, max(status[2], compression), max(status[3], magnitude)};
        end if;
      end if;
    end for;
  end loads;
  annotation(Documentation(info="<html>
<p><code>segmentPoints</code> finds the closest points on two capsule centrelines. Compare
their separation with the combined radii when examining the contact loads between moving
links.</p>
</html>"));
end SelfContact;
