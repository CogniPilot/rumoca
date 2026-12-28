// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Split "One substep with an explicit interface after constraint assembly"
  import Body = RumPakStd.Entities.UnitreeG1;
  function buildSystem
    input Real q[36], v[35], target[29], friction, offset[3];
    output Real mass[35,35], rhs[35], smooth[35], J[Body.Constrained.maxGroups,3,Body.Data.maxContactColumns];
    output Integer column[Body.Constrained.maxGroups,Body.Data.maxContactColumns], edges[Body.Constrained.maxGroups];
    output Real mu[Body.Constrained.maxGroups], weight[Body.Constrained.maxRows], reference[Body.Constrained.maxRows];
    output Integer contacts, rows, limits;
  algorithm
    (mass,rhs,J,column,edges,mu,weight,reference,contacts,rows,limits) :=
      Body.Constrained.assemble(q,v,target,friction,offset,DeviceRounding.inverseNorm(q[4:7]),
        Body.Constrained.maxRows);
    smooth := DeviceRounding.solve(mass,rhs);
  end buildSystem;

  function advanceSystem
    input Real q[36], v[35], warm[35];
    input Real mass[35,35], rhs[35], smooth[35], J[:,3,Body.Data.maxContactColumns];
    input Integer column[size(J,1),Body.Data.maxContactColumns], edges[size(J,1)];
    input Real mu[size(J,1)], weight[:], reference[size(weight,1)];
    input Integer contacts, rows, limits;
    output Real state[109];
  protected
    Real position[36], velocity[35], acceleration[35], rate[35];
    Integer iterations;
  algorithm
    (acceleration,rate,iterations) := DeviceRounding.newton(mass,rhs,warm,J,column,edges,
      mu,weight,reference,rows,Body.Data.meanInertia,10,1e-8,limits,smooth);
    (position,velocity) := DeviceRounding.applyRate(q,v,mass,rate);
    state := cat(1,position,velocity,acceleration,{1.0*iterations,1.0*contacts,1.0*rows});
  end advanceSystem;

  function step
    input Real q[36], v[35], warm[35], target[29], friction, offset[3];
    output Real state[109];
  protected
    Real mass[35,35], rhs[35], smooth[35], J[Body.Constrained.maxGroups,3,Body.Data.maxContactColumns];
    Integer column[Body.Constrained.maxGroups,Body.Data.maxContactColumns], edges[Body.Constrained.maxGroups];
    Real mu[Body.Constrained.maxGroups], weight[Body.Constrained.maxRows], reference[Body.Constrained.maxRows];
    Integer contacts, rows, limits;
  algorithm
    (mass,rhs,smooth,J,column,edges,mu,weight,reference,contacts,rows,limits) :=
      buildSystem(q,v,target,friction,offset);
    state := advanceSystem(q,v,warm,mass,rhs,smooth,J,column,edges,mu,weight,reference,
      contacts,rows,limits);
  end step;

  input Real q[36] = Body.Data.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real state[109];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    state = step(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1Split;
