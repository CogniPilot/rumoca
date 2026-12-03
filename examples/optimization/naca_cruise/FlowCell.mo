// SPDX-License-Identifier: Apache-2.0
model FlowCell "Steady section flow, one finite-difference cell per kernel call"
  import CFD=Rumoca.CFD.ArtificialCompressibility2D;
  Real u(start=1),v(start=0),q(start=0);
  input Real uw,vw,qw,ue,ve,qe,us,vs,qs,un,vn,qn;
  input Real interiorU,interiorV,interiorQ,boundary,outlet,damping;
equation
  der(u)=(1-boundary)*CFD.transport(u,u,v,uw,ue,us,un,qw,qe,4/112,0.01,damping)
    +boundary*((1-outlet)+outlet*interiorU-u)/0.05;
  der(v)=(1-boundary)*CFD.transport(v,u,v,vw,ve,vs,vn,qs,qn,4/112,0.01,damping)
    +boundary*(outlet*interiorV-v)/0.05;
  der(q)=(1-boundary)*CFD.pressureRate(q,qw,qe,qs,qn,uw,ue,vs,vn,4/112,0.01,9)
    +boundary*((1-outlet)*interiorQ-q)/0.05;
end FlowCell;
