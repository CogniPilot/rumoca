within RumPakStd.Worlds.Outdoor.Ocean;
model BoardwalkCocktail "Glass, liquid and loose cocktail pieces on the island boardwalk"
  constant Integer sphereCount = 52;
  parameter Real gravity(unit="m/s2") = 9.80665;
  parameter Real emptyMass(unit="kg") = .061;
  parameter Real drinkMass(unit="kg") = .096;
  parameter Real height(unit="m") = .164;
  parameter Real footRadius(unit="m") = .034;
  parameter Real lipRadius(unit="m") = .039;
  parameter Real centreHeight(unit="m") = .080;
  parameter Real floorStiffness(unit="N/m") = 1350;
  input Real duckSpheres[sphereCount,7]=zeros(sphereCount,7)
    "World-axis sphere centres, radius and velocity relative to the original glass base";
  input Real floor[6]=zeros(6) "Floor heights at the glass, four pieces and spill landing";
  output Real position[3] "Glass base relative to its original position";
  output Real quaternion[4](start={1,0,0,0}, each fixed=true) "Glass rotation, scalar first";
  output Real liquidFraction(start=1, fixed=true);
  output Real spill[7] "Spout position, velocity, and liquid fraction lost per second";
  output Real puddle[4] "Resting spill centre and deposited fraction";
  output Real pieces[4,7] "Three ice cubes and umbrella: positions, Euler angles, released flag";
  output Real glassCapsules[3,3] "Capsule radius, half-length and vertical centre from the glass base";
  output Real glassFoot[8,4] "Foot sphere centres and radii, relative to the glass base";
  output Real glassLip[8,3] "Rim support points, relative to the glass base";
  output Real pieceRadii[4] "Loose piece floor collision radii";
protected
  constant Real releaseCos[4]={.69,.63,.57,.85};
  constant Real pieceMass[4]={.0017,.0017,.0017,.0021};
  constant Real pieceRadius[4]={.0075,.0075,.0075,.021};
  constant Real footSampleRadius=.004;
  constant Real rimAngles[8]={2*3.141592653589793*(i-1)/8 for i in 1:8};
  constant Real stowed[4,3]={{-.013,.004,.137},{.006,-.013,.140},{.012,.013,.138},{.016,-.019,.243}};
  Real mass;
  Real inertia;
  Real centre[3](start={0,0,centreHeight-(emptyMass+drinkMass)*gravity/(8*floorStiffness)}, each fixed=true);
  Real velocity[3](each start=0,each fixed=true);
  Real omega[3](each start=0,each fixed=true);
  Real basis[3,3],up[3];
  Real floorWrench[6],duckWrench[6];
  Real spillDirection[3],lipArm[3],lipSpeed[3],rate,flightTime;
  Real spillMoment[2](each start=0,each fixed=true);
  Real tilt[3];
  Real itemArm[4,3];
  LoosePiece piece[4](mass=pieceMass, radius=pieceRadius, umbrella={false,false,false,true},
    each gravity=gravity);

  model LoosePiece
    parameter Real mass;
    parameter Real radius;
    parameter Real gravity;
    parameter Boolean umbrella=false annotation(Evaluate=true);
    input Boolean tip;
    input Real floor;
    input Real stowedPosition[3],stowedVelocity[3],stowedAngles[3],stowedSpin[3];
    output Real pose[7];
  protected
    discrete Boolean released(start=false,fixed=true);
    Real position[3](each start=0,each fixed=true);
    Real velocity[3](each start=0,each fixed=true);
    Real angles[3](each start=0,each fixed=true);
    Real spin[3](each start=0,each fixed=true);
    Rumoca.Collision.ContactPoint contact;
    Real force[3];
  equation
    contact=Rumoca.Collision.planeSphere({0,0,floor},{0,0,1},position,zeros(3),radius);
    force=if released then contactForce(contact,velocity,if umbrella then 22 else 64,1.8,.45,1e-5) else zeros(3);
    der(position)=if released then velocity else zeros(3);
    der(velocity)=if released then force/mass-{0,0,gravity}-(if umbrella then 4 else .16)*velocity else zeros(3);
    der(angles)=if released then spin else zeros(3);
    der(spin)=-(if noEvent(force[3]>1e-4) then 20 elseif umbrella then 2.8 else .7)*spin
      + (if umbrella and released then 3*cross(velocity,{0,0,1}) else zeros(3));
    pose=if released then cat(1,position,angles,{1}) else cat(1,stowedPosition,stowedAngles,{0});
    when tip and not pre(released) then
      released=true;
      reinit(position,stowedPosition);
      reinit(velocity,stowedVelocity);
      reinit(angles,stowedAngles);
      reinit(spin,stowedSpin);
    end when;
  end LoosePiece;

  function rotation
    input Real q[4];
    output Real R[3,3];
  protected
    Real w;
    Real x;
    Real y;
    Real z;
  algorithm
    w:=q[1]; x:=q[2]; y:=q[3]; z:=q[4];
    R:={{1-2*(y*y+z*z),2*(x*y-w*z),2*(x*z+w*y)},
        {2*(x*y+w*z),1-2*(x*x+z*z),2*(y*z-w*x)},
        {2*(x*z-w*y),2*(y*z+w*x),1-2*(x*x+y*y)}};
  end rotation;

  function contactForce "Glass material response at a witness point from the Collision library"
    import Rumoca.MultiBodyLie.Contact.contactSoftplus;
    input Rumoca.Collision.ContactPoint point;
    input Real velocity[3];
    input Real stiffness;
    input Real damping;
    input Real friction;
    input Real smoothing;
    output Real f[3];
  protected
    Real approach;
    Real normal;
    Real slip[3];
  algorithm
    f:=zeros(3);
    if point.gap<50*smoothing then
      approach:=point.n*velocity;
      slip:=velocity-approach*point.n;
      normal:=stiffness*contactSoftplus(-point.gap,smoothing)*contactSoftplus(1-damping*approach,.05);
      f:=normal*(point.n-friction*slip/sqrt(slip*slip+.02^2));
    end if;
  end contactForce;

  function boardWrench
    input Real centre[3];
    input Real R[3,3];
    input Real velocity[3];
    input Real omega[3];
    input Real floor;
    input Real centreHeight;
    input Real foot[8,4];
    input Real lip[8,3];
    input Real stiffness;
    output Real wrench[6];
  protected
    Real arm[3];
    Real f[3];
    Rumoca.Collision.ContactPoint contact;
  algorithm
    wrench:=zeros(6);
    for which in 1:2 loop
      for i in 1:8 loop
        arm:=R*((if which==1 then foot[i,1:3] else lip[i,:])-{0,0,centreHeight});
        contact:=Rumoca.Collision.planeSphere({0,0,floor},{0,0,1},centre,arm,if which==1 then foot[i,4] else 0);
        f:=contactForce(contact,velocity+cross(omega,contact.armA),stiffness,2.2,.50,1e-5);
        wrench:=wrench+cat(1,f,cross(contact.armA,f));
      end for;
    end for;
  end boardWrench;

  function animalWrench
    input Real spheres[:,7];
    input Real centre[3];
    input Real basis[3,3];
    input Real velocity[3];
    input Real omega[3];
    input Real centreHeight;
    input Real capsules[3,3];
    input Real foot[8,4];
    output Real wrench[6];
  protected
    Real offset[3];
    Real level;
    Real radius;
    Real arm[3];
    Real load;
    Real strongest;
    Real force[3];
    Rumoca.Collision.ContactPoint candidate;
    Rumoca.Collision.ContactPoint point;
  algorithm
    wrench:=zeros(6);
    strongest:=0;
    for i in 1:size(spheres,1) loop
      radius:=spheres[i,4];
      if radius>0 then
        offset:=spheres[i,1:3]-centre;
        if offset*offset < (.15+radius)^2 then
          level:=offset*basis[:,3]+centreHeight;
          point:=Rumoca.Collision.ContactPoint(gap=.002,n=zeros(3),armA=zeros(3),armB=zeros(3));
          for c in 1:3 loop
            if abs(level-capsules[c,3])<capsules[c,1]+capsules[c,2]+radius+.001 then
              candidate:=Rumoca.Collision.sphereCapsule(spheres[i,1:3],zeros(3),radius,centre,
                (capsules[c,3]-centreHeight)*basis[:,3],basis[:,3],capsules[c,2],capsules[c,1]);
              if candidate.gap<point.gap then point:=candidate; end if;
            end if;
          end for;
          if abs(level-foot[1,3])<radius+foot[1,4]+.001 then
            for c in 1:8 loop
              candidate:=Rumoca.Collision.sphereSphere(spheres[i,1:3],zeros(3),radius,centre,
                basis*(foot[c,1:3]-{0,0,centreHeight}),foot[c,4]);
              if candidate.gap<point.gap then point:=candidate; end if;
            end for;
          end if;
          if point.gap<.001 then
            arm:=point.armB+.5*point.gap*point.n;
            force:=contactForce(Rumoca.Collision.flipped(point),velocity+cross(omega,arm)-spheres[i,5:7],410,.85,.18,2e-5);
            load:=force*force;
            // Several nearby samples can cover the same sole or body panel.
            if load>strongest then
              strongest:=load;
              if load>100 then force:=10*force/sqrt(load); end if;
              wrench:=cat(1,force,cross(arm,force));
            end if;
          end if;
        end if;
      end if;
    end for;
  end animalWrench;

equation
  glassCapsules={{.008,.010,.020},{.72*lipRadius,.028,.082},{.88*lipRadius,.003,height-.003-.88*lipRadius}};
  glassFoot={{(footRadius-footSampleRadius)*cos(rimAngles[i]),(footRadius-footSampleRadius)*sin(rimAngles[i]),
    footSampleRadius,footSampleRadius} for i in 1:8};
  glassLip={{lipRadius*cos(rimAngles[i]),lipRadius*sin(rimAngles[i]),height} for i in 1:8};
  pieceRadii=pieceRadius;
  mass=emptyMass+drinkMass*max(0,liquidFraction);
  inertia=mass*.0026;
  basis=rotation(quaternion);
  up=basis[:,3];
  position=centre-centreHeight*up;
  floorWrench=boardWrench(centre,basis,velocity,omega,floor[1],centreHeight,glassFoot,glassLip,floorStiffness);
  duckWrench=animalWrench(duckSpheres,centre,basis,velocity,omega,centreHeight,glassCapsules,glassFoot);
  der(centre)=velocity;
  der(velocity)=(floorWrench[1:3]+duckWrench[1:3]-.025*velocity)/mass-{0,0,gravity};
  der(omega)=(floorWrench[4:6]+duckWrench[4:6]-.00026*omega)/inertia;
  der(quaternion)=.5*cat(1,{-omega*quaternion[2:4]},
    quaternion[1]*omega+cross(omega,quaternion[2:4]))+6*(1-quaternion*quaternion)*quaternion;

  spillDirection=(up*up[3]-{0,0,1})/sqrt(max(1e-5,1-up[3]^2));
  lipArm=(height-centreHeight)*up+lipRadius*spillDirection;
  lipSpeed=velocity+cross(omega,lipArm)+.27*spillDirection;
  rate=8*max(0,liquidFraction)*noEvent(max(0,min(1,(.76-up[3])/.5)));
  der(liquidFraction)=-rate;
  spill=cat(1,centre+lipArm,lipSpeed,{rate});
  flightTime=(lipSpeed[3]+sqrt(lipSpeed[3]^2+2*gravity*max(0,centre[3]+lipArm[3]-floor[6])))/gravity;
  der(spillMoment)=rate*(centre[1:2]+lipArm[1:2]+flightTime*lipSpeed[1:2]);
  puddle=cat(1,spillMoment/max(1e-6,1-liquidFraction),{floor[6],1-liquidFraction});
  tilt={atan2(basis[3,2],up[3]),asin(max(-1,min(1,-basis[3,1]))),atan2(basis[2,1],basis[1,1])};

  for i in 1:4 loop
    itemArm[i,:]=basis*(stowed[i,:]-{0,0,centreHeight});
    piece[i].floor=floor[i+1];
    piece[i].tip=up[3]<releaseCos[i];
    piece[i].stowedPosition=centre+itemArm[i,:];
    piece[i].stowedVelocity=velocity+cross(omega,itemArm[i,:])+.08*spillDirection;
    piece[i].stowedAngles=tilt;
    piece[i].stowedSpin=omega+{0,0,.9*i};
    pieces[i,:]=piece[i].pose;
  end for;
end BoardwalkCocktail;
