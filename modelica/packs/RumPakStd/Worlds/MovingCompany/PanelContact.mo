// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package PanelContact "Sensitivity probes using the ECS material law and axis-aligned supports"
  import C = Rumoca.Collision;

  function exterior "Closest features when the sphere centre or capsule axis stays outside the solid"
    input Real probe[9] "Position, relative velocity, stiffness, damping and friction";
    input Real panel[6] "Box centre and half lengths in the contact frame";
    input Real radius;
    input Real extent[3] "Half segment length along one box axis, zero for a sphere";
    output Real load[4] "Force on probe and signed gap";
  protected
    Real p[3],d[3],length,gap,h[3];
  algorithm
    p:=probe[1:3]-panel[1:3];
    // Sweeping a box by an axis-parallel segment extends just that axis.
    h:=panel[4:6]+extent;
    d:={p[i]-min(h[i],max(-h[i],p[i])) for i in 1:3};
    length:=sqrt(d*d);
    gap:=length-radius;
    load[1:3]:=C.forceAtGap(gap,d/length,probe[4:6],probe[7],probe[8],probe[9],.0001,.01);
    load[4]:=gap;
  end exterior;

  function finger "Fingertip aligned with the opening, centred outside the solid panel"
    input Real probe[9];
    input Real panel[6];
    output Real load[4];
  algorithm
    load:=exterior(probe,panel,.007,{0,.010,0});
  end finger;
  function support "Spherical corner of the carton contacting a stair tread"
    input Real probe[9];
    input Real panel[6];
    input Real radius;
    output Real load[4];
  algorithm
    load:=exterior(probe,panel,radius,zeros(3));
  end support;
  function transfer "Symmetric vertical subspace of Checks.Lift, including first contact and liftoff"
    input Real state[2] "Rise from initial centre and speed";
    input Real drive[3] "Fingertip displacement, fingertip speed and carton mass";
    input Real shape[3] "Slot half-height, finger radius and time step";
    output Real next[3] "Rise, speed and supporting load from eight fingers";
  protected
    Real finger[3],support[3],velocity,load;
  algorithm
    finger:=C.forceAtGap(shape[1]-shape[2]+state[1]-drive[1],{0,0,-1},
      {0,0,drive[2]-state[2]},1e5,12.,.8,.0001,.01);
    load:=-8*finger[3];
    support:=C.forceAtGap(state[1],{0,0,1},{0,0,state[2]},1e5,12.,.8,.0001,.01);
    velocity:=state[2]+shape[3]*((load+4*support[3])/drive[3]-9.80665);
    next:={state[1]+shape[3]*velocity,velocity,load};
  end transfer;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.MovingCompany.PanelContact.support\">support</a>
isolates a spherical carton corner against a tread.
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.PanelContact.transfer\">transfer</a>
keeps only symmetric vertical motion in the lift experiment. Its state is the rise
from the initial centre and vertical speed.</p>
<p>Use the reduced calculation to inspect changes near first contact and liftoff. For the
freely moving carton with separate finger contacts, see
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Checks.Lift\">Lift</a>.</p>
</html>"));
end PanelContact;
