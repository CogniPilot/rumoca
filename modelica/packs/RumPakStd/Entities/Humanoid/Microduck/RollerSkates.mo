within RumPakStd.Entities.Humanoid.Microduck;
model RollerSkates "Rigid-jaw MicroDuck with passive Pollen inline skates"
  import MB = Rumoca.MultiBodyLie;
  extends JawLocked(
    leftSoleContact(k=0),
    rightSoleContact(k=0),
    leftFoot(m=.02087,r_CM={-.00680626,-.0143677,-.0151851},I_11=4.85529e-6,I_22=9.6767e-6,
      I_33=8.22681e-6,I_21=-3.18897e-7,I_31=5.6657e-8,I_32=1.31522e-7),
    rightFoot(m=.0208701,r_CM={.00680653,-.0143679,-.0149822},I_11=4.8595e-6,I_22=9.68066e-6,
      I_33=8.22663e-6,I_21=3.18865e-7,I_31=-6.7107e-8,I_32=1.66791e-7));

  input Real wheelGroundHeight[4](each unit="m")=zeros(4) "World support elevations for left front, left rear, right front, right rear";
  input Real wheelGroundSlope[4,2]=zeros(4,2) "dz/dx and dz/dy of each wheel's support plane; zero is horizontal";
  input Real wheelForce[4,3](each unit="N")=zeros(4,3) "Additional force per wheel, world axes";
  input Real wheelMoment[4,3](each unit="N.m")=zeros(4,3) "Additional moment about each axle, world axes";
  PassiveWheel wheel[4](
    axlePosition={{-.0395,-.0325,-.0147},{.0255,-.0325,-.0147},{.0395,-.0325,-.0144819},{-.0255,-.0325,-.0144819}},
    axleRotation={0,0,180,180},
    groundHeight=wheelGroundHeight,
    groundSlope=wheelGroundSlope,
    additionalForce=wheelForce,
    additionalMoment=wheelMoment);
  model PassiveWheel "A passive wheel with a compliant finite-width tread contact"
    parameter Real axlePosition[3](each unit="m") "Axle centre in the ankle frame";
    parameter Real axleRotation(unit="deg")=0 "Fixed rotation about the ankle Y axis";
    parameter Real radius(unit="m")=.015;
    parameter Real halfWidth(unit="m")=.004;
    parameter Real bearingDamping(unit="N.m.s/rad")=0 "Viscous bearing loss between the tire and its axle";
    input Real groundHeight(unit="m") "World z intercept of the ground plane at x = y = 0";
    input Real groundSlope[2]={0,0} "dz/dx and dz/dy of the ground plane; zero is horizontal";
    input Real additionalForce[3](each unit="N")=zeros(3);
    input Real additionalMoment[3](each unit="N.m")=zeros(3);
    MB.Interfaces.Frame_a ankle;
    MB.Parts.FixedRotation axle(r=axlePosition,n={0,1,0},angle=axleRotation,animation=false);
    MB.Joints.Revolute bearing(n={0,0,1},armature=1e-4,phi(fixed=true),w(fixed=true),animation=false);
    Modelica.Mechanics.Rotational.Components.Damper bearingLoss(d=bearingDamping);
    MB.Parts.Body tire(m=.00447401,I_11=2.8556e-7,I_22=2.8556e-7,I_33=5.3687e-7,I_31=-6e-12,animation=false);
    MB.Forces.WorldForceAndTorque contact(animation=false);
    output Real centre[3](each unit="m") "Wheel centre in ENU";
    output Real toWorld[3,3] "Rotation from wheel axes to world axes";
    output Real probe[3](each unit="m") "Ground contact witness in ENU";
    output Real normalForce(unit="N") "Ground normal load";
    output Real axleRate(unit="rad/s") "Wheel speed relative to ankle";
    Real axis[3], velocity[3], angularVelocity[3], arm[3], force[3];
  equation
    connect(ankle,axle.frame_a);
    connect(axle.frame_b,bearing.frame_a);
    connect(bearingLoss.flange_a,bearing.axis);
    connect(bearingLoss.flange_b,bearing.support);
    connect(bearing.frame_b,tire.frame_a);
    connect(tire.frame_a,contact.frame_b);
    centre=tire.r_0;
    toWorld=transpose(tire.frame_a.R.T);
    velocity=tire.v_0;
    angularVelocity=toWorld*tire.frame_a.R.w;
    axis=toWorld[:,3];
    (arm,force,normalForce)=Rumoca.Collision.rollingCylinderContact(centre,axis,velocity,angularVelocity,
      groundHeight,radius,halfWidth,1500,7,.0001,.035,.012,groundSlope);
    probe=centre+arm;
    contact.force=force+additionalForce;
    contact.torque=cross(arm,force)+additionalMoment;
    axleRate=bearing.w;
  end PassiveWheel;
equation
  connect(leftFoot.frame_a,wheel[1].ankle);
  connect(leftFoot.frame_a,wheel[2].ankle);
  connect(rightFoot.frame_a,wheel[3].ankle);
  connect(rightFoot.frame_a,wheel[4].ankle);
end RollerSkates;
