// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.MultiBodyLie;
package LoopClosure "Constraints between two frames in a revolute tree"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;
  import Constraints = Rumoca.MultiBodyLie.TreeConstraints;

  record Attachments "Both local frames survive the merging of welded links"
    parameter Integer count(min=0)=0 annotation(Evaluate=true);
    parameter Integer body[count,2]=fill(1,count,2);
    parameter Real point[count,2,3]=zeros(count,2,3);
    parameter Real basis[count,2,3,3];
    parameter Integer mask[count,6]=fill(1,count,6) "Translation then rotation, in the first frame";
    parameter Integer projected[count]=fill(0,count)
      "One if the independent-coordinate map already enforces this loop";
  end Attachments;

  function residual "Coincidence error on the locked axes only"
    input Attachments links;
    input Real p[:,3],R[size(p,1),3,3];
    output Real error[links.count,6];
  protected
    Integer a,b;
    Real A[3,3],B[3,3],gap[3],angle[3];
  algorithm
    error := zeros(links.count,6);
    for i in 1:links.count loop
      a := links.body[i,1];
      b := links.body[i,2];
      A := R[a,:,:]*links.basis[i,1,:,:];
      B := R[b,:,:]*links.basis[i,2,:,:];
      gap := transpose(A)*(p[b,:]+R[b,:,:]*links.point[i,2,:]-p[a,:]-R[a,:,:]*links.point[i,1,:]);
      angle := Quat.log_map(Quat.from_DCM(transpose(A)*B));
      error[i,:] := links.mask[i,:] .* cat(1,gap,angle);
    end for;
    annotation(Inline=false);
  end residual;
  function relativeMotion "Body speeds relative to the common floating base in world axes"
    input Integer parent[:];
    input Real p[size(parent,1),3];
    input Real axis[size(parent,1)-1,3];
    input Real rates[size(parent,1)-1];
    output Real linear[size(parent,1),3];
    output Real angular[size(parent,1),3];
  protected
    Integer j;
  algorithm
    linear := zeros(size(parent,1),3);
    angular := zeros(size(parent,1),3);
    for i in 2:size(parent,1) loop
      j := parent[i];
      linear[i,:] := linear[j,:]+cross(angular[j,:],p[i,:]-p[j,:]);
      angular[i,:] := angular[j,:]+axis[i-1,:]*rates[i-1];
    end for;
  end relativeMotion;

  function path "Signed ancestry difference from attachment one to attachment two"
    input Integer parent[:], pair[2];
    output Integer signum[size(parent,1)];
  protected
    Integer b;
  algorithm
    signum := fill(0,size(parent,1));
    for side in 1:2 loop
      b := pair[side];
      while b>1 loop
        signum[b] := signum[b]+(if side==1 then -1 else 1);
        assert(parent[b]>=1 and parent[b]<b,"Expected parent-first closure tree");
        b := parent[b];
      end while;
    end for;
  end path;

  function rows "Relative twist Jacobian and its convective derivative times speed"
    input Attachments links;
    input Integer parent[:];
    input Real p[size(parent,1),3], R[size(parent,1),3,3], axis[size(parent,1)-1,3];
    input Integer coordinate[size(parent,1)+5];
    input Real multiplier[size(parent,1)+5], speed[:];
    output Real J[6*links.count,size(speed,1)];
    output Real bias[6*links.count];
  protected
    Integer a,b,k,row;
    Integer direction[size(parent,1)];
    Real linear[size(parent,1),3],angular[size(parent,1),3];
    Real intoFrame[3,3],offset[3],point[3],v[3],n[3],dn[3],arm[3],darm[3],jcol[6],dcol[6];
  algorithm
    J := zeros(6*links.count,size(speed,1));
    bias := zeros(6*links.count);
    (linear,angular) := relativeMotion(parent,p,axis,
      {multiplier[i+5]*speed[coordinate[i+5]] for i in 2:size(parent,1)});
    for i in 1:links.count loop
      if links.projected[i]==0 then
        a := links.body[i,1];
        b := links.body[i,2];
        direction := path(parent,links.body[i,:]);
        intoFrame := transpose(R[a,:,:]*links.basis[i,1,:,:]);
        offset := R[b,:,:]*links.point[i,2,:];
        point := p[b,:]+offset;
        v := linear[b,:]+cross(angular[b,:],offset);
        for j in 2:size(parent,1) loop
          k := coordinate[j+5];
          n := direction[j]*multiplier[j+5]*axis[j-1,:];
          dn := cross(angular[j,:]-angular[a,:],n);
          arm := point-p[j,:];
          darm := v-linear[j,:]-cross(angular[a,:],arm);
          jcol := cat(1,intoFrame*cross(n,arm),intoFrame*n);
          dcol := cat(1,intoFrame*(cross(dn,arm)+cross(n,darm)),intoFrame*dn);
          for s in 1:6 loop
            row := 6*(i-1)+s;
            J[row,k] := J[row,k]+links.mask[i,s]*jcol[s];
            bias[row] := bias[row]+links.mask[i,s]*dcol[s]*speed[k];
          end for;
        end for;
      end if;
    end for;
  end rows;

  function project "Enforce J*a + der(J)*v = 0 with critically damped drift correction"
    input Attachments links;
    input Integer parent[:];
    input Real p[size(parent,1),3], R[size(parent,1),3,3], axis[size(parent,1)-1,3];
    input Integer coordinate[size(parent,1)+5];
    input Real multiplier[size(parent,1)+5], speed[:], free[size(speed,1)];
    input Real packed[:];
    input Integer starts[size(speed,1)+1], columns[size(packed,1)];
    input Real error[links.count,6];
    input Real frequency(min=0) "Constraint stabilization in rad/s";
    output Real corrected[size(speed,1)];
    output Real independentRows "Rank diagnostic carried with the continuous solve";
  protected
    Integer rank;
    constant Real eps=2.220446049250313e-16;
    Boolean accepted;
    Real lower[size(packed,1)],inverseDiagonal[size(speed,1)],scale[size(speed,1)];
    Real J[6*links.count,size(speed,1)],motion[size(speed,1),6*links.count];
    Real response[6*links.count,6*links.count];
    Real target[6*links.count],bias[6*links.count],remaining[6*links.count];
  algorithm
    (lower,inverseDiagonal,scale,accepted) := Inertia.factorScaled(packed,starts,columns,eps);
    assert(accepted,"Loop constraints require positive inertia on all independent coordinates");
    (J,bias) := rows(links,parent,p,R,axis,coordinate,multiplier,speed);
    (motion,response) := Constraints.response(lower,inverseDiagonal,starts,columns,J,scale);
    target := -bias-J*(free+2*frequency*speed);
    for i in 1:links.count loop
      if links.projected[i]==0 then
        target[6*i-5:6*i] := target[6*i-5:6*i]-frequency^2*error[i,:];
      end if;
    end for;
    (corrected,rank,remaining) := Constraints.projectRedundant(motion,response,free,target,eps);
    independentRows := rank;
    assert(max(abs(remaining))<1e-7*(1+max(abs(target))),"Inconsistent or singular loop constraints");
    annotation(Inline=false);
  end project;
  annotation(Documentation(info="<html>
<p>Specify the attachment pairs and locked directions in
<a href=\"modelica://Rumoca.MultiBodyLie.LoopClosure.Attachments\">Attachments</a>. Use
<a href=\"modelica://Rumoca.MultiBodyLie.LoopClosure.residual\">residual</a> to inspect
mismatch, then
<a href=\"modelica://Rumoca.MultiBodyLie.LoopClosure.project\">project</a> to correct
free acceleration. The stabilization frequency is an angular frequency in rad/s.</p>
<p>Compare <code>independentRows</code> with the requested constraint count to detect
redundant directions in the current configuration.</p>
</html>"));
end LoopClosure;
