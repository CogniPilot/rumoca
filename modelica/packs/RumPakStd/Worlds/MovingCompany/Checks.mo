// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package Checks "Executable contact regressions for the handling course"

  model StairContacts "Check sole normals and contact arms against the ECS stair solids"
    constant Real radius=.025;
    constant Real normal[7,3]={{-1,0,0},{0,0,1},{-.6,0,.8},{-1,0,0},
      {0,0,1},{0,1,0},{0,0,1}};
    Real distance=.024+.002*time;
    Real centers[7,3]={{-distance,0,.075},{.16,0,.15+distance},
      {-.6*distance,0,.15+.8*distance},{-.027,0,.075},{-.10,0,distance},
      {.16,.75+distance,.075},{4.30,0,1.5+distance}};
    Rumoca.Simulation.Systems.SurfaceContacts surfaces(nProbes=7,nObstacles=Flight.count+1,
      margin=.003,position=zeros(3),offsets=centers,radii=fill(radius,7),
      enclosure=5,terrain=zeros(7),boxes=cat(1,Flight.steps,Layout.landing));
    Real gapError[7],normalError[7,3],armError[7,3];
  equation
    for i in 1:7 loop
      gapError[i]=abs(surfaces.witnesses[i,1]-(if i==4 then .002 else distance-radius));
      assert(gapError[i]<1e-10,"Incorrect signed distance to stair");
      for k in 1:3 loop
        normalError[i,k]=abs(surfaces.witnesses[i,k+1]-normal[i,k]);
        armError[i,k]=abs(surfaces.witnesses[i,k+4]-(centers[i,k]-radius*normal[i,k]));
        assert(normalError[i,k]<1e-10 and armError[i,k]<1e-10,
          "Incorrect stair normal or moment arm");
      end for;
    end for;
    annotation(experiment(StopTime=1,Interval=.05));
  end StairContacts;

  function force "A model fingertip crossing a lateral panel with no floor load"
    input Real dimensions[3];
    input Real finger[3];
    output Real load[3];
  protected
    Real rows[CartonGeometry.count,6];
    Real f[2,3],torque[2,3],queries;
  algorithm
    rows:=CartonGeometry.shapes(dimensions);
    (f,torque,queries):=Rumoca.Collision.worldWrenches({zeros(3),finger},
      fill({1.,0,0,0,1,0,0,0,1},2),zeros(2,3),zeros(2,3),
      cat(1,CartonGeometry.kind,{Rumoca.Collision.ShapeKind.Capsule}),cat(1,fill(1,CartonGeometry.count),{2}),cat(1,rows[:,1:3],zeros(1,3)),
      cat(1,fill(identity(3),CartonGeometry.count),{[0.,1,0;-1,0,0;0,0,1]}),
      cat(1,rows[:,4:6],[.007,.010,0]),fill(1,CartonGeometry.count+1),cat(1,CartonGeometry.group,{4}),
      fill(Rumoca.Collision.ShapeKind.Plane,0),zeros(0,3),zeros(0,3,3),zeros(0,3),fill(1,0),fill(1,0),
      {1e5},{12.},{.8},{.0001},{.01},CartonGeometry.mask,fill(true,2,2));
    assert(max(abs(f[1,:]+f[2,:]))<1e-9,"Hand and carton loads must balance");
    load:=f[1,:];
  end force;

  function openings "Probe the centre, lip and end of both slots on every carton"
    output Integer checks;
  protected
    Real dims[3],p[3],load[3];
  algorithm
    checks:=0;
    for i in 1:size(Layout.cartonSizes,1) loop
      dims:=Layout.cartonSizes[i,:];
      for side in -1:2:1 loop
        p:={0,side*(dims[2]-Layout.handhold[4])/2,dims[3]/2-Layout.handhold[3]};
        for step in -2:2 loop
          load:=force(dims,p+{0,step*.012,0});
          assert(max(abs(load))<1e-8,"Handhold blocked along the insertion path");
        end for;
        load:=force(dims,p+{0,0,.015});
        assert(load[3]>1,"No upward reaction at the upper lip");
        load:=force(dims,p-{0,0,.015});
        assert(load[3]<-1,"No downward reaction at the lower lip");
        load:=force(dims,p+{.056,0,0});
        assert(load[1]>1,"No lateral reaction at the right end");
        load:=force(dims,p-{.056,0,0});
        assert(load[1]<-1,"No lateral reaction at the left end");
        checks:=checks+9;
      end for;
    end for;
  end openings;

  function compareWitness "Test the support reduction on the full ECS sphere and capsule algorithms"
    import C = Rumoca.Collision;
    input Real p[9];
    input Real b[6];
    input Boolean finger;
    output Real err;
  protected
    C.ContactPoint witness;
    Real reduced[4],actual[4];
  algorithm
    if finger then
      witness:=C.capsuleBox(p[1:3],zeros(3),{0,1,0},.01,.007,zeros(3),b[1:3],identity(3),b[4:6]);
      reduced:=PanelContact.finger(p,b);
    else
      witness:=C.sphereBox(p[1:3],zeros(3),.012,zeros(3),b[1:3],identity(3),b[4:6]);
      reduced:=PanelContact.support(p,b,.012);
    end if;
    actual[1:3]:=C.contactForce(witness,p[4:6],C.Material(k=p[7],d=p[8],mu=p[9]));
    actual[4]:=witness.gap;
    err:=max(abs(actual-reduced));
  end compareWitness;

  function witnessAgreement "Check each feature and perturbations on both sides"
    output Real error;
  protected
    Real points[7,3]={{.02,.003,0},{.017,.001,.0143},{.018,0,.01401},{.01,.015,.0151},
      {.08,.05,.0116},{.166,.05,.0097},{.165,.754,.0098}};
    Real p[9],b[6];
  algorithm
    error:=0;
    for i in 1:7 loop
      for axis in 1:9 loop
        for side in -1:1 loop
          p:=cat(1,points[i,:],{.015,-.009,.023,1e5,12.,.8});
          b:=if i<5 then {0,0,.0605,.195,.0025,.0395} else {0,0,-.075,.16,.75,.075};
          p[axis]:=p[axis]+side*max(.001,abs(p[axis]))*1e-5;
          error:=max(error,compareWitness(p,b,i<5));
        end for;
      end for;
    end for;
    assert(error<1e-8,"Reduced contact must agree with the ECS witnesses");
  end witnessAgreement;

  model Witnesses
    final parameter Real discrepancy=witnessAgreement() annotation(Evaluate=false);
  end Witnesses;

  model Apertures "All handhold probes through the collision system"
    final parameter Integer n=openings() annotation(Evaluate=false);
    output Integer count=n;
  equation
    assert(count==18*size(Layout.cartonSizes,1),"Missing handhold probes");
  end Apertures;

  model SetDown "Drop the reference carton onto the destination, clear of the stairs"
    extends Handling(carton(p_start={Layout.destination[1],Layout.destination[2],world.cartonSize[3]/2+.002}));
    output Real clearance=carton.p[3]-world.cartonSize[3]/2;
    output Real load=carton.shell.wrench[3];
  equation
    when time>=.35 then
      assert(abs(clearance)<.002 and abs(load-world.g*world.cartonMass)<1,
        "The floor should support the carton at the destination");
    end when;
    annotation(experiment(StopTime=.4,Interval=.0005,Tolerance=1e-6));
  end SetDown;

  model Lift "Prescribed paired fingers lift a freely moving box from the landing"
    extends Handling(final nHands=8,final handT=fill([0,1,0;-1,0,0;0,0,1],8));
    parameter Real amplitude(unit="m")=.12;
    Real lift,speed;
    output Real height=carton.p[3]-world.cartonCenter[3];
    output Real supported=-sum(hands[i].wrench[3] for i in 1:nHands);
  equation
    lift=if time<.1 then 0 else if time<.7 then amplitude/2*(1-cos(Modelica.Constants.pi*(time-.1)/.6)) else amplitude;
    speed=if time<.1 or time>=.7 then 0 else amplitude/1.2*Modelica.Constants.pi*sin(Modelica.Constants.pi*(time-.1)/.6);
    for i in 1:nHands loop
      hands[i].position=world.cartonCenter+{(mod(i-1,4)-1.5)*.022,
        (if i<=4 then -1 else 1)*(world.cartonSize[2]-Layout.handhold[4])/2,
        world.cartonSize[3]/2-Layout.handhold[3]+lift};
      hands[i].rotation=CartonGeometry.axes;
      hands[i].velocity={0,0,speed};
      hands[i].spin=zeros(3);
    end for;
    when time>=.09 then
      assert(abs(height)<.002 and abs(supported)<1e-4,"Carton should settle on the landing before pickup");
    end when;
    when time>=.95 then
      assert(height>.10 and height<.11 and abs(supported-world.g*world.cartonMass)<1,
        "The fingers should support the entire free carton at rest");
    end when;
    annotation(experiment(StopTime=1,Interval=.001,Tolerance=1e-6));
  end Lift;
  annotation(Documentation(info="<html>
<p>Start with
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Checks.SetDown\">SetDown</a> to
inspect bottom clearance and vertical shell load as a carton starts 2 mm above the
floor.
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Checks.Apertures\">Apertures</a>
exercises the handhold openings through the collision system.</p>
<p>For <a href=\"modelica://RumPakStd.Worlds.MovingCompany.Checks.Lift\">Lift</a> compare
the rise of the freely moving carton with the vertical support supplied by the
prescribed fingers. The default finger amplitude is 0.12 m.</p>
</html>"));
end Checks;
