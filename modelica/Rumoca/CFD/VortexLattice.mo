// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD;
package VortexLattice "Steady horseshoe vortices on coupled lifting surfaces"
  constant Real inverseFourPi=0.07957747154594767;
  constant Real airDensity(unit="kg/m3")=1.225;

  function boundVelocity "Regularized velocity of a finite line vortex per unit circulation"
    input Real p[3],a[3],b[3],core;
    output Real velocity[3];
  protected
    Real first[3],last[3],axis[3],perpendicular[3];
    Real coreSquared,firstSquared,lastSquared,firstLength,lastLength,axisSquared,along,firstAlong,lastAlong;
    Boolean beyond,crossAxis;
  algorithm
    first:=p-a;
    last:=p-b;
    axis:=b-a;
    coreSquared:=core^2;
    firstSquared:=first*first;
    lastSquared:=last*last;
    firstLength:=sqrt(firstSquared+coreSquared);
    lastLength:=sqrt(lastSquared+coreSquared);
    axisSquared:=axis*axis;
    // Both projections come from the one through the midpoint, so firstAlong-lastAlong is
    // axisSquared with one rounding. Projected separately, far from a short segment, each
    // would lose about eps*|axis|*|first|, and their difference is what the velocity reads.
    along:=axis*(p-0.5*(a+b));
    firstAlong:=along+0.5*axisSquared;
    lastAlong:=along-0.5*axisSquared;
    // Beyond one end, firstAlong/firstLength-lastAlong/lastLength subtracts nearly equal
    // terms. With firstAlong-lastAlong=axis*axis and |perpendicular|^2+coreSquared*(axis*axis)
    // equal to axis*axis times the regularized squared distance from the line, the difference
    // over that denominator is a sum. Between the ends the two terms already add.
    beyond:=firstAlong*lastAlong>0;
    // The perpendicular is the cross of the shortest pair. That is the axis and the nearer
    // end's vector beyond an end, or beside the segment when both ends are longer than the
    // axis (firstSquared-lastSquared=firstAlong+lastAlong); otherwise first and last.
    crossAxis:=beyond or min(firstSquared,lastSquared)>axisSquared;
    perpendicular:=cross(if crossAxis then axis else first,
      if crossAxis and firstSquared<=lastSquared then first else last);
    velocity:=perpendicular*(inverseFourPi*
      (if beyond then firstAlong+lastAlong else firstAlong*lastLength-lastAlong*firstLength)/
      (if beyond then (firstAlong*lastLength+lastAlong*firstLength)*firstLength*lastLength else
      firstLength*lastLength*max(1e-24,perpendicular*perpendicular+coreSquared*axisSquared)));
  end boundVelocity;

  function trailingVelocity "Regularized velocity of a semi-infinite line vortex per unit circulation"
    input Real p[3],origin[3],downstream[3],core;
    output Real velocity[3];
  protected
    Real delta[3],perpendicular[3],coreSquared;
  algorithm
    delta:=p-origin;
    perpendicular:=cross(downstream,delta);
    coreSquared:=core^2;
    velocity:=inverseFourPi*perpendicular*(1+(downstream*delta)/sqrt(delta*delta+coreSquared))/
      (perpendicular*perpendicular+coreSquared);
  end trailingVelocity;

  function wakeVelocity
    input Real p[3],a[3],b[3],downstream[3],core;
    output Real velocity[3];
  algorithm
    velocity:=trailingVelocity(p,b,downstream,core)-trailingVelocity(p,a,downstream,core);
  end wakeVelocity;

  function horseshoeVelocity "Bound segment plus both trailing legs, the legs sharing their regularized distances"
    input Real p[3],a[3],b[3],downstream[3],core;
    output Real velocity[3] "Equal to boundVelocity(p,a,b,core)+wakeVelocity(p,a,b,downstream,core)";
  protected
    Real first[3],last[3],rootNormal[3],tipNormal[3];
    Real coreSquared,firstLength,lastLength;
  algorithm
    first:=p-a;
    last:=p-b;
    coreSquared:=core^2;
    firstLength:=sqrt(first*first+coreSquared);
    lastLength:=sqrt(last*last+coreSquared);
    rootNormal:=cross(downstream,first);
    tipNormal:=cross(downstream,last);
    velocity:=boundVelocity(p,a,b,core)+
      (inverseFourPi*tipNormal*(1+(downstream*last)/lastLength)/(tipNormal*tipNormal+coreSquared)-
      inverseFourPi*rootNormal*(1+(downstream*first)/firstLength)/(rootNormal*rootNormal+coreSquared));
  end horseshoeVelocity;

  function geometry "Quarter-chord bound segment and core radius used by the solver"
    input Real corners[4,3];
    output Real root[3],tip[3],core;
  protected
    Real chord[3],span[3];
  algorithm
    root:=0.75*corners[1,:]+0.25*corners[2,:];
    tip:=0.75*corners[4,:]+0.25*corners[3,:];
    chord:=0.5*(corners[2,:]-corners[1,:]+corners[3,:]-corners[4,:]);
    span:=tip-root;
    core:=max(0.002,0.04*min(sqrt(chord*chord),sqrt(span*span)));
  end geometry;

  function velocityAt "Velocity induced by the solved horseshoes in a uniform incident flow"
    input Real p[3],incident[3],downstream[3],root[:,3],tip[size(root,1),3],core[size(root,1)],gamma[size(root,1)];
    output Real velocity[3]=incident;
  algorithm
    for j in 1:size(root,1) loop
      velocity:=velocity+gamma[j]*horseshoeVelocity(p,root[j,:],tip[j,:],downstream,core[j]);
    end for;
  end velocityAt;

  function streamline "Fixed-time midpoint integration through a steady horseshoe field"
    input Real seed[3],incident[3],root[:,3],tip[size(root,1),3],core[size(root,1)],gamma[size(root,1)],dt;
    input Integer steps(min=1);
    output Real path[steps+1,3];
  protected
    Real direction[3],velocity[3],midpoint[3];
  algorithm
    assert(dt>0 and steps>0 and incident*incident>0,"Streamline requires positive step and incident speed");
    direction:=incident/sqrt(incident*incident);
    path[1,:]:=seed;
    for i in 1:steps loop
      velocity:=velocityAt(path[i,:],incident,direction,root,tip,core,gamma);
      midpoint:=path[i,:]+0.5*dt*velocity;
      path[i+1,:]:=path[i,:]+dt*velocityAt(midpoint,incident,direction,root,tip,core,gamma);
    end for;
  end streamline;

  function solveCirculation "Circulation from the normal-velocity constraints by Rumoca.LinearAlgebra.solve; zero when a pivot is no larger than 1e-8"
    input Real coefficients[:,:];
    input Real rhs[size(coefficients,1)];
    output Real gamma[size(coefficients,1)];
  protected
    Real solution[size(coefficients,1),1];
    Real column[size(coefficients,1),1];
    Boolean accepted;
  algorithm
    for i in 1:size(coefficients,1) loop
      column[i,1] := rhs[i];
    end for;
    (solution, accepted) := Rumoca.LinearAlgebra.solve(coefficients, column, 1e-8);
    gamma := zeros(size(coefficients,1));
    if accepted then
      gamma := solution[:,1];
    end if;
  end solveCirculation;

  function solve "Solve interacting lifting surfaces against their mutual induced velocities"
    input Real corners[:,4,3] "Root-leading, root-trailing, tip-trailing, tip-leading in a common frame";
    input Real air[size(corners,1),3] "Air velocity relative to the surface at each collocation point, m/s";
    input Real wakeDirection[3] "A common direction pointing downstream";
    input Boolean activePanels[size(corners,1)]=fill(true,size(corners,1)) "Panels eligible for attached flow";
    input Real density(unit="kg/m3")=airDensity;
    output Real force[size(corners,1),3] "Inviscid panel lift and induced drag, N";
    output Real effectiveAir[size(corners,1),3] "Effective air velocity at the center of each bound vortex, m/s";
    output Real circulation[size(corners,1)] "Signed circulation in the root to tip direction, m2/s";
  protected
    Real root[size(corners,1),3],tip[size(corners,1),3],collocation[size(corners,1),3];
    Real normal[size(corners,1),3],core[size(corners,1)],center[3],span[3],chord[3],downstream[3],induced[3],diagonal;
    Real a[3],b[3],radius,centerAir[3];
    Real coefficients[size(corners,1),size(corners,1)],rhs[size(corners,1)],influence[size(corners,1)];
    Boolean active[size(corners,1)];
  algorithm
    downstream:=wakeDirection;
    if downstream*downstream<1e-12 then
      downstream:={sum(air[:,1]),sum(air[:,2]),sum(air[:,3])};
    end if;
    if downstream*downstream<1e-12 then
      downstream:={1,0,0};
    end if;
    downstream:=downstream/sqrt(downstream*downstream);
    for i in 1:size(corners,1) loop
      (a,b,radius):=geometry(corners[i,:,:]);
      root[i,:]:=a;tip[i,:]:=b;core[i]:=radius;
      collocation[i,:]:=.125*(corners[i,1,:]+corners[i,4,:])+.375*(corners[i,2,:]+corners[i,3,:]);
      chord:=.5*(corners[i,2,:]-corners[i,1,:]+corners[i,3,:]-corners[i,4,:]);
      span:=tip[i,:]-root[i,:];
      normal[i,:]:=cross(chord,span);
      active[i]:=activePanels[i] and normal[i,:]*normal[i,:]>1e-12;
      normal[i,:]:=normal[i,:]/max(1e-6,sqrt(normal[i,:]*normal[i,:]));
    end for;
    coefficients:=zeros(size(corners,1),size(corners,1));
    rhs:=zeros(size(corners,1));
    for i in 1:size(corners,1) loop
      influence:=zeros(size(corners,1));
      if active[i] then
        for j in 1:size(corners,1) loop
          if active[j] then
            induced:=horseshoeVelocity(collocation[i,:],root[j,:],tip[j,:],downstream,core[j]);
            influence[j]:=normal[i,:]*induced;
          end if;
        end for;
      end if;
      diagonal:=influence[i];
      if abs(diagonal)>1e-5 then
        coefficients[i,:]:=influence/diagonal;
        rhs[i]:=-(air[i,:]*normal[i,:])/diagonal;
      else
        coefficients[i,i]:=1;
      end if;
    end for;
    circulation:=solveCirculation(coefficients,rhs);
    for i in 1:size(corners,1) loop
      center:=.5*(root[i,:]+tip[i,:]);
      centerAir:=air[i,:];
      for j in 1:size(corners,1) loop
        if abs(circulation[j])>0 then
          if i<>j then
            induced:=horseshoeVelocity(center,root[j,:],tip[j,:],downstream,core[j]);
          else
            induced:=wakeVelocity(center,root[j,:],tip[j,:],downstream,core[j]);
          end if;
          centerAir:=centerAir+circulation[j]*induced;
        end if;
      end for;
      effectiveAir[i,:]:=centerAir;
      force[i,:]:=density*circulation[i]*cross(centerAir,tip[i,:]-root[i,:]);
    end for;
  end solve;
  annotation(Documentation(info="<html>
<p>For steady attached flow, pass panel corners in a common frame to
<a href=\"modelica://Rumoca.CFD.VortexLattice.solve\">solve</a> along with relative
velocities in m/s and a downstream wake direction. The output gives inviscid forces in
newtons and signed circulation in m²/s per panel.</p>
<p>A zero circulation vector may also indicate rejection of a small pivot in
<a href=\"modelica://Rumoca.CFD.VortexLattice.solveCirculation\">solveCirculation</a>.
Check the panel geometry before interpreting zero loads.</p>
</html>"));
end VortexLattice;
