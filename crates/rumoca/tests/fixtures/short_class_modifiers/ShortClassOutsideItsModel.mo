package K
  model Part parameter Real k=1; input Real u=0; Real y=k*u; end Part;
  model K1 "the short class is used in a nested model that has its own v"
    Real v=time; model Q=Part(u=v);
    model Inner Real v=3; Q q; end Inner;
    Inner i; end K1;
  model K2Def "short class defined here reads this model's parameter g" parameter Real g=5; model Q=Part(k=g); end K2Def;
  model K2 "used in another model that has its own g" parameter Real g=9; K2Def.Q q; Real seen=q.k; end K2;
  model K3Base Real v=time; model Q=Part(u=v); end K3Base;
  model K3 "used through a component of the defining class's subclass: fine" extends K3Base; Q q; end K3;
  package KP constant Real c=6; model Q=Part(k=c); end KP;
  model K4 "package short class used in a model with its own c" constant Real c=1; KP.Q q; Real seen=q.k; end K4;
  model K5Def "short class defined here reads this model's constant c" constant Real c=4; model Q=Part(k=c); end K5Def;
  model K5 "used in another model that has its own c: a constant reads the same anywhere" constant Real c=9; K5Def.Q q; Real seen=q.k; end K5;
end K;
package J
  model Part parameter Real k=1; input Real u=0; Real y=k*u; end Part;
  model Host replaceable model P = Part; P p; end Host;
  model J1 "same name: the short class reads this model's k through a redeclared alias"
    parameter Real k=5; model Driven = Part(u=k); extends Host(redeclare model P = Driven); end J1;
  model J2 "same, on a component" parameter Real k=5; model Driven = Part(u=k); Host h(redeclare model P = Driven); end J2;
  model J3 "same name, direct" parameter Real k=5; model Driven = Part(u=k); Driven d; end J3;
  model J4 "replaceable short class reads this model's k" parameter Real k=5; replaceable model Q = Part(u=k); Q q; end J4;
end J;
