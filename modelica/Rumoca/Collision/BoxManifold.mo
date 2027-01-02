// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Collision;
package BoxManifold "World-frame contact between two finite oriented boxes"

  function face "Box face whose outward normal has the largest component along direction"
    input Real center[3],axes[3,3],half[3],direction[3];
    output Real corners[4,3];
    output Real alignment,projectedArea;
  protected
    Integer k,p,q;
    Real d[3],middle[3],u[3],v[3];
  algorithm
    d:=axes*direction;
    k:=1;
    for i in 2:3 loop
      if abs(d[i])>abs(d[k]) then k:=i; end if;
    end for;
    alignment:=abs(d[k]);
    middle:=center+sign(d[k])*half[k]*axes[k,:];
    p:=1+mod(k,3);
    q:=1+mod(k+1,3);
    projectedArea:=4*half[p]*half[q]*alignment;
    u:=half[p]*axes[p,:];
    v:=half[q]*axes[q,:];
    corners:={middle-u-v,middle+u-v,middle+u+v,middle-u+v};
  end face;

  function edge "Supporting segment when the separating normal comes from an edge cross product"
    input Real center[3],axes[3,3],half[3],direction[3];
    output Real middle[3],axis[3],length;
  protected
    Real d[3];
    Integer k;
  algorithm
    d:=axes*direction;
    k:=1;
    for i in 2:3 loop
      if abs(d[i])<abs(d[k]) then k:=i; end if;
    end for;
    axis:=axes[k,:];
    length:=half[k];
    middle:=center;
    for i in 1:3 loop
      if i<>k then middle:=middle+sign(d[i])*half[i]*axes[i,:]; end if;
    end for;
  end edge;

  function contacts "Return up to four midpoints relative to box B's centre and a normal from B to A"
    import C = Rumoca.Collision;
    input Real delta[3] "Centre A minus centre B in world coordinates";
    input Real a[3,3],b[3,3] "Rows are the box axes in world coordinates";
    input Real halfA[3],halfB[3],margin;
    output Real mid[4,3],normal[3],gap[4];
    output Integer count;
    output Real coverage "Fraction of the smaller projected face supported by the other";
  protected
    Real hit[7],faceA[4,3],faceB[4,3],cosA,cosB;
    Real area,footprint,areaA,areaB;
    Real onA[4,3],onB[4,3];
    Real p[3],u[3],l,q[3],v[3],h;
    C.ContactPoint witness;
  algorithm
    mid:=zeros(4,3);
    gap:=zeros(4);
    count:=0;
    coverage:=1;
    hit:=C.orientedBoxSupport(delta,halfA,a,zeros(3),halfB,b,margin);
    normal:=hit[2:4];
    if hit[1]>margin then return; end if;
    (faceA,cosA,areaA):=face(delta,a,halfA,-normal);
    (faceB,cosB,areaB):=face(zeros(3),b,halfB,normal);
    if max(cosA,cosB)>=1-1e-10 then
      if cosB>=cosA then
        (onB,onA,gap,count,area):=C.ConvexManifold.clipWithArea(faceB,4,faceA,4,normal,normal,margin);
      else
        (onA,onB,gap,count,area):=C.ConvexManifold.clipWithArea(faceA,4,faceB,4,-normal,-normal,margin);
      end if;
      // Scale the spring load by the covered fraction. Adjacent coplanar
      // supports then share the load instead of each supplying a full patch.
      footprint:=min(areaA,areaB);
      if footprint>0 then coverage:=min(1,area/footprint); end if;
      for j in 1:4 loop
        if j>count then break; end if;
        mid[j,:]:=(onA[j,:]+onB[j,:])/2;
      end for;
    else
      (p,u,l):=edge(delta,a,halfA,-normal);
      (q,v,h):=edge(zeros(3),b,halfB,normal);
      witness:=C.capsuleCapsule(zeros(3),p,u,l,0,zeros(3),q,v,h,0);
      mid[1,:]:=(witness.armA+witness.armB)/2;
      gap[1]:=hit[1];
      count:=1;
    end if;
    annotation(Documentation(info="<html>
<p>Supply the centre of A relative to B, with each box's world axes as matrix rows. Use
half lengths for the dimensions and the same length unit for the margin. The normal
points from B toward A. Add B's centre to each returned midpoint to obtain a world
position.</p>
<p>Only the first <code>count</code> rows are meaningful. A positive margin can include a
small positive gap, so check the gap before interpreting a point as penetration.</p>
</html>"));
  end contacts;

  function wrenches "Evaluate the material law at each shared contact midpoint"
    import C = Rumoca.Collision;
    input Real originA[3],originB[3],centerA[3],centerB[3];
    input Real a[3,3],b[3,3],halfA[3],halfB[3];
    input Real vA[3],vB[3],wA[3],wB[3];
    input C.Material material;
    output Real forceA[3],torqueA[3],forceB[3],torqueB[3];
  protected
    Real delta[3],mid[4,3],normal[3],gap[4],armA[3],armB[3];
    Real fa[3],ta[3],fb[3],tb[3],coverage;
    Integer count;
    C.ContactPoint point;
  algorithm
    delta:=(originA-originB)+(centerA-centerB);
    (mid,normal,gap,count,coverage):=contacts(delta,a,b,halfA,halfB,C.clearMargin*material.eps);
    forceA:=zeros(3); torqueA:=zeros(3);
    forceB:=zeros(3); torqueB:=zeros(3);
    for j in 1:4 loop
      if j>count then break; end if;
      armA:=centerA+(mid[j,:]-delta);
      armB:=centerB+mid[j,:];
      point:=C.ContactPoint(gap[j],normal,armA+gap[j]/2*normal,armB-gap[j]/2*normal);
      (fa,ta,fb,tb):=C.wrenchesAtPoint(point,armA,armB,vA,wA,vB,wB,material);
      forceA:=forceA+coverage*fa; torqueA:=torqueA+coverage*ta;
      forceB:=forceB+coverage*fb; torqueB:=torqueB+coverage*tb;
    end for;
  end wrenches;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Collision.BoxManifold.contacts\">contacts</a> to
distinguish a face patch from an edge contact between oriented boxes. A face can
return up to four midpoints, while an edge pair returns one. Use <code>count</code> to
test for contact. The coverage factor can remain one even when the boxes are
separated.</p>
</html>"));
end BoxManifold;
