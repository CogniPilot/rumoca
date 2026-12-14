// SPDX-License-Identifier: Apache-2.0
within Rumoca.FEA;
function cantilever "Plane Euler–Bernoulli bending under piecewise uniform transverse load"
  input Real length[:](each unit="m") "Positive element lengths, root to tip";
  input Real rigidity[size(length,1)](each unit="N.m2") "Positive bending stiffness EI per element";
  input Real load[size(length,1)](each unit="N/m") "Uniform signed transverse load per element";
  input Real tipForce(unit="N")=0 "Signed transverse force at the final node";
  output Real displacement[size(length,1)+1](each unit="m") "Signed transverse displacement, root to tip";
  output Real rotation[size(length,1)+1](each unit="rad") "Slope of displacement along the beam, root to tip";
  output Real rootMoment[size(length,1)](each unit="N.m") "Signed inboard section moment per element";
protected
  Integer n=size(length,1),i,j;
  Real stiffness[2*n,4]=zeros(2*n,4),rhs[2*n,1]=zeros(2*n,1),solution[2*n,1];
  Real element[4,4],equivalent[4],h,state[4];
  Boolean ok;
algorithm
  assert(n>0 and min(length)>0 and min(rigidity)>0,"Beam elements need positive length and EI");
  rhs[2*n-1,1]:=tipForce;
  for e in 1:n loop
    h:=length[e];
    element:=rigidity[e]/h^3*[12,6*h,-12,6*h;6*h,4*h^2,-6*h,2*h^2;-12,-6*h,12,-6*h;6*h,2*h^2,-6*h,4*h^2];
    equivalent:=load[e]*h*{0.5,h/12,0.5,-h/12};
    for a in 1:4 loop
      i:=2*e-4+a;
      if i>0 then
        rhs[i,1]:=rhs[i,1]+equivalent[a];
        for b in 1:4 loop
          j:=2*e-4+b;
          if j>0 and j<=i then stiffness[i,1+i-j]:=stiffness[i,1+i-j]+element[a,b];end if;
        end for;
      end if;
    end for;
  end for;
  (solution,ok):=Rumoca.LinearAlgebra.solveBandedSPD(stiffness,rhs);
  assert(ok,"Cantilever stiffness lost positive definiteness");
  displacement[1]:=0; rotation[1]:=0;
  for e in 1:n loop
    h:=length[e];displacement[e+1]:=solution[2*e-1,1];rotation[e+1]:=solution[2*e,1];
    state:={displacement[e],rotation[e],displacement[e+1],rotation[e+1]};
    rootMoment[e]:=load[e]*h^2/12-rigidity[e]/h^3*({6*h,4*h^2,-6*h,2*h^2}*state);
  end for;
  annotation(Documentation(info="<html>
<h4>Model and inputs</h4>
<p>The beam has one transverse displacement and one rotation per node.
The two degrees of freedom at node 1 are fixed. Positive distributed
load and tip force act in the positive transverse direction. The
rotation is the displacement derivative along the root-to-tip coordinate.</p>
<p>Each two-node element uses cubic Hermite basis functions and constant
bending stiffness. The uniform distributed load is integrated against
the same basis to obtain equivalent nodal forces and moments. The
assembled system uses a symmetric lower band with three subdiagonals and
is solved by
<a href=\"modelica://Rumoca.LinearAlgebra.solveBandedSPD\">solveBandedSPD</a>.</p>

<h4>Reading the outputs</h4>
<p>Element <code>e</code> joins nodes <code>e</code> and <code>e+1</code>.
<code>rootMoment[e]</code> is the section moment at its inboard node.
The external clamp reaction is <code>-rootMoment[1]</code>.</p>
<p>For a uniform beam of span <em>L</em> under tip force <em>F</em> alone,
the tip displacement is <em>F L<sup>3</sup> / (3 EI)</em>, the tip rotation
is <em>F L<sup>2</sup> / (2 EI)</em> and the external clamp reaction moment
is <em>-F L</em>.</p>

<h4>Reference</h4>
<p><a href=\"https://teachbooks.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html\">TU Delft:
Euler–Bernoulli beam elements</a>. Section 4.1 derives the element from
the weak form.</p>
</html>"));
end cantilever;
