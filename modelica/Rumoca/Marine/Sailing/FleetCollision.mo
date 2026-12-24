within Rumoca.Marine.Sailing;
model FleetCollision "Sampled hull contacts against vessels and wildlife"
  extends Rumoca.Simulation.Systems.Collision;
  parameter Real kind;
  parameter Real contactPeriod(unit="s")=2*Rumoca.Simulation.Systems.contactTick;
  parameter Real wildlifeLength(unit="m")=0 "Hull length for wildlife contact, zero disables wildlife";
  parameter Real wildlifeHalfWidth(unit="m")=0,wildlifeSpacing(unit="m")=0,wildlifeDraft(unit="m")=0;
  input Real wildlifeMass(unit="kg")=0 "Vessel mass for wildlife contact";
  input Real animals[2,6]=zeros(2,6) "Legacy whale and shark poses in ENU";
  input Real animalTraffic[10,9]=zeros(10,9) "Moving wildlife poses and velocities in ENU";
  input Real animalJoints[10,4]=zeros(10,4) "Wildlife articulation";
  discrete output Real animalWrench[6](each start=0,each fixed=true) "Wildlife force and moment in ENU";
  input Real pose[7],tilt[2],traffic[4,9],trafficTilt[4,2],sceneTraffic[6,9],sceneTilt[6,2],collisionRank;
  discrete output Real peerForce[3](each start=0,each fixed=true),peerContact[4](each start=0,each fixed=true);
  discrete output Real sceneForce[3](each start=0,each fixed=true),sceneContact[6](each start=0,each fixed=true),committeeReaction[3](each start=0,each fixed=true);
  function contactSection "Circle centre and radius in the hull's waterline plane"
    input Real kind;
    input Integer hull,station;
    output Real centerRadius[3];
  protected
    constant Real sloop[7,2]=[-.93,.18;-.68,.26;-.31,.335;.12,.321;.52,.258;.83,.19;1.10,.11];
  algorithm
    centerRadius:=if kind>.5 then {.95*(station-3),(3-2*hull)*1.02,.49}
      else {sloop[station,1],0,sloop[station,2]};
  end contactSection;

  function frameToWorld
    input Real yaw,heel,pitch;
    output Real R[3,3];
  protected
    import Rumoca.MultiBodyLie.Frames.axisRotationT;
  algorithm
    R:=transpose(axisRotationT(1,heel)*axisRotationT(2,pitch)*axisRotationT(3,yaw));
  end frameToWorld;

  function againstHull "Contact witnesses on a triangulated hull"
    input Real meshPose[7],meshTilt[2],meshKind,otherPose[7],otherTilt[2],otherKind,scale;
    output Real force[2],momentMesh,momentOther,peak;
  protected
    final parameter Real pontoon[96,3]=Shore.pontoonVertices(),cruiser[96,3]=Shore.cruiserVertices();
    final parameter Integer faces[188,3]=Shore.pontoonFaces();
    final parameter Real launch[42,3]=Shore.committeeVertices();
    final parameter Integer launchFaces[80,3]=Shore.committeeFaces();
    Real a[3,3],b[3,3],shift[3],test[3],sample[3],point[3],rel[3],intersect[4],n[3],drag[2];
    Real candidateForce[2],candidateA,candidateB;
    Real disk[3],depth,strongest,horizontal,rate,f,armA[3],armB[3],leverA[2],leverB[2],radius;
  algorithm
    force:=zeros(2);momentMesh:=0;momentOther:=0;peak:=0;
    a:=frameToWorld(meshPose[3],meshTilt[1],meshTilt[2]);
    b:=frameToWorld(otherPose[3],otherTilt[1],otherTilt[2]);
    shift:={otherPose[1]-meshPose[1],otherPose[2]-meshPose[2],otherPose[7]-meshPose[7]};
    for h in 1:(if meshKind<1.5 then 2 else 1) loop
      strongest:=0;candidateForce:=zeros(2);candidateA:=0;candidateB:=0;
      for k in 1:(if otherKind>.5 and otherKind<1.5 then 2 else 1) loop
        for i in 1:(if otherKind>2.5 then 42 elseif otherKind>.5 then 96 else 7) loop
          if otherKind>.5 and otherKind<1.5 then
            sample:=pontoon[i,:]+{0,(3-2*k)*1.02,0};
            radius:=.026;
          elseif otherKind>=1.5 and otherKind<2.5 then
            sample:=cruiser[i,:];
            radius:=.026;
          elseif otherKind>2.5 then
            sample:=launch[i,:];
            radius:=.018;
          else
            disk:=contactSection(otherKind,1,i);
            sample:={disk[1],disk[2],-.07};
            radius:=disk[3];
          end if;
          point:=b*sample;
          rel:=shift+point;
          test:=transpose(a)*rel;
          intersect:=if meshKind<1.5 then Shore.pontoonGap(test-{0,(3-2*h)*1.02,0},pontoon,radius,faces,true)
            elseif meshKind<2.5 then Shore.cruiserGap(test,cruiser,radius,faces)
            else Shore.committeeGap(test,launch,radius,launchFaces);
          depth:=radius-intersect[1];
          if depth>0 then
            n:=a*intersect[2:4];
            horizontal:=sqrt(n[1]^2+n[2]^2);
            depth:=depth*horizontal;
            if horizontal>1e-5 then
              drag:={n[1],n[2]}/horizontal;
              armB:=point;armA:=rel-intersect[1]*n;
              leverA:={-armA[2],armA[1]};leverB:={-armB[2],armB[1]};
              rate:=drag*({otherPose[4]-meshPose[4],otherPose[5]-meshPose[5]}+otherPose[6]*leverB-meshPose[6]*leverA);
              f:=scale*max(0,22000*min(.24,depth)-680*min(1,depth/.012)*rate);
              if f>strongest then
                strongest:=f;
                candidateForce:=-f*drag;candidateA:=-f*(drag*leverA);candidateB:=f*(drag*leverB);
              end if;
            end if;
          end if;
        end for;
      end for;
      force:=force+candidateForce;momentMesh:=momentMesh+candidateA;momentOther:=momentOther+candidateB;
      peak:=max(peak,strongest);
    end for;
  end againstHull;

  function contactHeightRange "Conservative vertical bounds of the contact geometry in world axes"
    input Real kind,tilt[2];
    output Real bounds[2];
  protected
    Real extents[4],vertical,side;
  algorithm
    // The longitudinal/lateral bounds cover the whole hull, including both
    // pontoons on the Hobie. The sloop witnesses include their radius.
    extents:=if kind>2.5 then {3.2,1.10,-.30,1.044}
      elseif kind>1.5 then {3.83,1.40,-.83,1.35}
      elseif kind>.5 then {2.55,1.25,-.41,.27}
      else {1.46,.34,-.41,.27};
    vertical:=cos(tilt[1])*cos(tilt[2]);
    side:=extents[1]*abs(sin(tilt[2]))+extents[2]*abs(sin(tilt[1])*cos(tilt[2]));
    bounds:={min(extents[3]*vertical,extents[4]*vertical)-side,
      max(extents[3]*vertical,extents[4]*vertical)+side};
  end contactHeightRange;

  function pontoonPenetration "Confirm deep crossings even when the hull surface samples miss each other"
    input Real separation[3],axesA[3,3],axesB[3,3];
    output Real depth;
  protected
    // Inner boxes follow the measured Shore.pontoonVertices loft. The inset
    // trapezoidal shell around them continues to drive first-touch contact.
    constant Real sections[5,5]=[-2.00,.088,.45,.068,.080;
      -1.175,-.005,.375,.125,.120; -.04,-.06,.76,.132,.130;
      1.135,-.044,.415,.100,.130; 1.84,.035,.29,.057,.085];
    Real centresA[10,3],centresB[10,3],half[10,3];
    Real centre[3];
    Integer section;
  algorithm
    centresA:=zeros(10,3);centresB:=zeros(10,3);half:=zeros(10,3);
    for hull in 1:10 loop
      section:=1+mod(hull-1,5);
      centre:={sections[section,1],if hull<=5 then 1.02 else -1.02,sections[section,2]};
      half[hull,:]:=sections[section,3:5];
      centresA[hull,:]:=axesA*centre;
      centresB[hull,:]:=separation+axesB*centre;
    end for;
    depth:=Rumoca.Collision.boxSetOverlapDepth(centresA,half,transpose(axesA),centresB,half,transpose(axesB),.015);
  end pontoonPenetration;

  function hullRecovery "A bounded, centre-to-centre separating force for already intersecting pontoons"
    input Real a[7],b[7],tiltA[2],tiltB[2],meshForce[2],rankDifference;
    output Real added[2];
  protected
    Real depth,delta[2],axis[2],displacement,speed;
  algorithm
    added:=zeros(2);
    delta:=a[1:2]-b[1:2];
    if delta*delta<40 then
      depth:=pontoonPenetration({-delta[1],-delta[2],b[7]-a[7]},
        frameToWorld(a[3],tiltA[1],tiltA[2]),frameToWorld(b[3],tiltB[1],tiltB[2]));
      if depth>.025 then
        // Once initial mesh witnesses cancel or point into a crossing,
        // move the two centres apart without choosing a different hull face.
        axis:=if delta*delta>1e-12 then delta elseif abs(sin((a[3]-b[3])/2))>1e-6
          then {cos(a[3])-cos(b[3]),sin(a[3])-sin(b[3])}
          else sign(rankDifference)*{-sin(a[3]),cos(a[3])};
        displacement:=sqrt(axis*axis);
        if displacement>1e-8 then
          axis:=axis/displacement;
          speed:=(a[4:5]-b[4:5])*axis;
          added:=Rumoca.Collision.boundedRecoveryLoad(depth,speed,meshForce*axis,.025,11,1.9,930,950,.055)*axis;
        end if;
      end if;
    end if;
  end hullRecovery;

  function contactWrench "Horizontal compliant vessel contact at sampled hull surfaces"
    input Real pose[7],traffic[:,9],kind;
    input Real tilt[2]=zeros(2),trafficTilt[size(traffic,1),2]=zeros(size(traffic,1),2);
    input Real collisionRank=0 "Distinct only for exactly coincident boats";
    output Real wrench[3],contact[size(traffic,1)],committeeReaction[3];
  protected
    Real otherPose[7],fa[2],fb[2],ma,mb,qa,qb,pa,pb;
    Real sliceA[3],sliceB[3],x,y,u,v,dx,dy,d,r,rate,f,armX,armY,otherX,otherY,mass,otherMass,scale;
    Real localHeight[2],peerHeight[2],recovery[2],meshForce[2];
  algorithm
    wrench:=zeros(3);contact:=zeros(size(traffic,1));committeeReaction:=zeros(3);
    mass:=if kind>1.5 then 3250 elseif kind>.5 then 206 else 64;
    localHeight:=contactHeightRange(kind,tilt)+fill(pose[7],2);
    for p in 1:size(traffic,1) loop
      if traffic[p,1]>.5 and (pose[1]-traffic[p,2])^2+(pose[2]-traffic[p,3])^2<100 then
        peerHeight:=contactHeightRange(traffic[p,9],trafficTilt[p,:])+fill(traffic[p,8],2);
        if min(localHeight[2],peerHeight[2])>=max(localHeight[1],peerHeight[1]) then
          otherMass:=if traffic[p,9]>2.5 then 1150 elseif traffic[p,9]>1.5 then 3250 elseif traffic[p,9]>.5 then 206 else 64;
          scale:=max(1,mass*otherMass/((mass+otherMass)*103));
          otherPose:=traffic[p,2:8];
          if kind>.5 then
            (fa,ma,qa,pa):=againstHull(pose,tilt,kind,otherPose,trafficTilt[p,:],traffic[p,9],scale);
            if traffic[p,9]>.5 then
              (fb,mb,qb,pb):=againstHull(otherPose,trafficTilt[p,:],traffic[p,9],pose,tilt,kind,scale);
              meshForce:=.5*(fa-fb);
              recovery:=if kind<1.5 and traffic[p,9]<1.5 then hullRecovery(pose,otherPose,tilt,
                trafficTilt[p,:],meshForce,collisionRank-max(0,traffic[p,1]-1)) else zeros(2);
              wrench:=wrench+cat(1,meshForce+recovery,{.5*(ma+qb)});
              contact[p]:=max(max(pa,pb),sqrt(recovery*recovery));
              if traffic[p,9]>2.5 then committeeReaction:=.5*cat(1,fb-fa,{qa+mb});end if;
            else
              wrench:=wrench+cat(1,fa,{ma});
              contact[p]:=pa;
            end if;
          elseif traffic[p,9]>.5 then
            (fb,mb,qb,pb):=againstHull(otherPose,trafficTilt[p,:],traffic[p,9],pose,tilt,kind,scale);
            wrench:=wrench+cat(1,-fb,{qb});
            contact[p]:=pb;
            if traffic[p,9]>2.5 then committeeReaction:=cat(1,fb,{mb});end if;
          else
            for i in 1:1 loop
              for j in 1:1 loop
                for k in 1:7 loop
                  sliceA:=contactSection(kind,i,k);
                  armX:=sliceA[1]*cos(pose[3])-sliceA[2]*sin(pose[3]);
                  armY:=sliceA[1]*sin(pose[3])+sliceA[2]*cos(pose[3]);
                  for l in 1:7 loop
                    sliceB:=contactSection(traffic[p,9],j,l);
                    otherX:=sliceB[1]*cos(traffic[p,4])-sliceB[2]*sin(traffic[p,4]);
                    otherY:=sliceB[1]*sin(traffic[p,4])+sliceB[2]*cos(traffic[p,4]);
                    dx:=pose[1]+armX-traffic[p,2]-otherX;dy:=pose[2]+armY-traffic[p,3]-otherY;
                    d:=sqrt(dx*dx+dy*dy);r:=sliceA[3]+sliceB[3];
                    if d<r and d>.0001 then
                      x:=dx/d;y:=dy/d;
                      u:=pose[4]-pose[6]*armY-traffic[p,5]+traffic[p,7]*otherY;
                      v:=pose[5]+pose[6]*armX-traffic[p,6]-traffic[p,7]*otherX;
                      rate:=u*x+v*y;f:=scale*max(0,850*(r-d)-55*rate);
                      wrench:=wrench+f*{x,y,armX*y-armY*x};
                      contact[p]:=max(contact[p],f);
                    end if;
                  end for;
                end for;
              end for;
            end for;
          end if;
        end if;
      end if;
    end for;
  end contactWrench;
equation
  when sample(0,contactPeriod) then
    animalWrench=if wildlifeLength>0 and (max(animals[:,1])>.5 or max(animalTraffic[:,1])>.5) then
      wildlifeContact(animals,{pose[1],pose[2],pose[7],tilt[1],tilt[2],pose[3]},pose[4:6],
        wildlifeMass,wildlifeLength,wildlifeHalfWidth,wildlifeSpacing,wildlifeDraft,animalTraffic,animalJoints)
      else zeros(6);
    (sceneForce,sceneContact,committeeReaction)=contactWrench(if kind<1.5 then pre(pose) else pose,sceneTraffic,kind,if kind<1.5 then pre(tilt) else tilt,sceneTilt,collisionRank);
    (peerForce,peerContact)=contactWrench(if kind<1.5 then pre(pose) else pose,traffic,kind,if kind<1.5 then pre(tilt) else tilt,trafficTilt,collisionRank);
  end when;
end FleetCollision;
