within RumPakStd.Entities;
partial model RegattaBase "Five-minute fleet starts and an equilateral triangular course"
  import Rumoca.Marine.Sailing.Shore;
  import Rumoca.Marine.Sailing.CommitteeFlag;
  parameter Integer buoyCapacity=8;
  final parameter Integer legCapacity=32;
  input Real courseBuoyCount=0;
  input Real courseLayout[buoyCapacity+1,2]=zeros(buoyCapacity+1,2)
    "East and north in metres, with the start pin first and the committee boat in the last slot";
  input Real courseLength=0;
  input Real courseRoute[legCapacity,3]=zeros(legCapacity,3)
    "Leg kind (1 port, -1 starboard, 2 gate) followed by one or two one-based mark indices";
  input Real courseFinish[2]={1,buoyCapacity+1}
    "One-based finish-line indices in port-to-starboard crossing order";
  input Real utc "Unix seconds from the browser clock";
  input Real finishAllowed=1 "Zero while the racer owes a turn penalty";
  input Real raceStart=0 "UTC of a host-scheduled start, zero for the regular UTC cycle";
  input Real east,north;
  parameter Real windBearing=atan2(4,10) "Direction the prevailing wind travels, counterclockwise from east";
  parameter Real gateEast=-10,gateNorth=-6.5,lineLength=40,legLength=200,zone=18
    "Length in metres of each mark's outside scoring gate";
  final parameter Real upE=-cos(windBearing),upN=-sin(windBearing);
  final parameter Real rightE=upN,rightN=-upE "Starboard when facing the wind";
  output Real pinEast,pinNorth,committeeEast,committeeNorth,markEast[2],markNorth[2];
  replaceable Real wakeTile[64,64];
  replaceable Real backgroundTile[32,32];
  input Real driftEast,driftNorth,tide,swellHeight;
  input Real windSea[12,4]=zeros(12,4) "Wind-frame wavevectors, amplitudes and phases of the short incident waves";
  input Real windSeaBearing=windBearing;
  replaceable Real hullWaveTile[64,64];
  input Real bowSources[14,6]=zeros(14,6),bowFrame[4]=zeros(4),bowSpeed[2]=zeros(2);
  input Real seaClockOffset=0 "Seconds added to local time for incident sea phase";
  parameter Real swellBearing=Rumoca.Marine.Environment.SpectralSea.swellBearing;
  input Real swellK=Rumoca.Marine.Environment.SpectralSea.swellK;
  input Real swellOmega=sqrt(Rumoca.Marine.Wreck.g*Rumoca.Marine.Environment.SpectralSea.swellK*
    tanh(Rumoca.Marine.Environment.SpectralSea.swellK*Rumoca.Marine.Environment.SpectralSea.nearshoreDepth));
  final parameter Real committeeContactVertices[42,3]=Shore.committeeVertices();
  final parameter Integer committeeContactFaces[80,3]=Shore.committeeFaces();
  final parameter Real committeeFittingVertices[Shore.committeeFittingCount,8,3]=Shore.committeeFittings();
  final parameter Integer fittingContactFaces[12,3]=Shore.boxFaces();
  final parameter Real committeePadGeometry[5]=cat(1,Shore.committeePadCenter,2*Shore.landingPadHalf);
  final parameter Real committeeMastTop=Shore.committeeMastTop;
  final parameter Real committeeMastX=Shore.committeeMastX;
  final parameter Real committeeBoardGeometry[5]=Shore.committeeBoard;
  output Real launchPose[3] "Elevation, roll and bow-up pitch of anchored launch [m,rad,rad]";
  Real stationE[4],stationN[4];
  Real water[4];
  discrete Real stamp(start=0,fixed=true);
  Real fraction;
  output Real markPose[buoyCapacity,3] "Heave, east-axis roll and bow-up pitch for each pyramid";
  Real buoySpeed[buoyCapacity,3],buoyState[buoyCapacity,3],markVelocity[buoyCapacity,2];
  final parameter Real bx[3]=RumPakStd.Entities.Buoy.bx,by[3]=RumPakStd.Entities.Buoy.by;
  final parameter Real pyramidHeight=RumPakStd.Entities.Buoy.height,pyramidDraft=RumPakStd.Entities.Buoy.draft;
  discrete Real buoyWater[buoyCapacity,3](each start=0,each fixed=true),lastBuoyWater[buoyCapacity,3](each start=0,each fixed=true);
  output Real buoyEast[buoyCapacity],buoyNorth[buoyCapacity],activeBuoys;
  input Real racerState[11](each start=0) "Enabled, yaw, roll, pitch, elevation, EN velocity, yaw rate, vertical speed and roll/pitch rates";
  parameter Real rigMarkStiffness(unit="N/m")=40000 "Effective compression stiffness of an inflated mark against tensioned wire";
  parameter Real rigMarkDamping(unit="N.s/m")=1400 "Closing-speed damping at the rig contact";
  input Real racerBowRig[4,7]=zeros(4,7) "Hull-frame capsule endpoints and radii for port/starboard bridles and both live forestay segments";
  input Real hullStations[7],hullWidths[7],hullOffset;
  discrete output Real markWrench[buoyCapacity,12](each start=0,each fixed=true) "Paired contact forces and moments in ENU";
  output Real racerLoad[6] "Total ENU contact load on the racer";
  input Real mooringWind[2]=zeros(2),mooringCurrent[2]=zeros(2) "Harbor wind and surface current EN, m/s";
  final parameter Real laidE[4]={gateEast-rightE*lineLength/2,gateEast+legLength*upE,
    gateEast+legLength*(upE/2-sqrt(3.0)*rightE/2),gateEast+rightE*lineLength/2};
  final parameter Real laidN[4]={gateNorth-rightN*lineLength/2,gateNorth+legLength*upN,
    gateNorth+legLength*(upN/2-sqrt(3.0)*rightN/2),gateNorth+rightN*lineLength/2};
  parameter Real anchorReach[4]={12,12,12,24} "Initial horizontal lead from body center to embedded anchor [m]";
  final parameter Real bowLead=3.06,bowHeight=1.06;
  final parameter Real anchorE[4]=laidE+upE*anchorReach,anchorN[4]=laidN+upN*anchorReach;
  final parameter Real anchorBed[4]={Shore.seabed(anchorE[i],anchorN[i]) for i in 1:4};
  final parameter Real defaultRode[4]={sqrt((anchorReach[i]-(if i==4 then bowLead else 0))^2+
    ((if i==4 then bowHeight else -pyramidDraft)-anchorBed[i])^2)+(if i==4 then .45 else .25) for i in 1:4}
    "Paid-out line measured between the seabed and fairlead with initial slack [m]";
  input Real localAir[buoyCapacity+1,2]={mooringWind for i in 1:buoyCapacity+1};
  Real lineForce[buoyCapacity+1,3],leadVelocity[buoyCapacity+1,3];
  RumPakStd.Entities.Powerboat.BostonWhaler190.Moored launch(id=buoyCapacity+1,meshId=3,
    heading=windBearing+Modelica.Constants.pi,origin=laid[buoyCapacity+1,:],water=water,current=mooringCurrent);
  CommitteeFlag flag(id=buoyCapacity+2,offset={committeeMastX,0,3.60},wind=localAir[buoyCapacity+1,:],deck=deckState);
  Rumoca.Marine.Environment.MooringLoads launchLoads(dragArea={2.1,5.2},center={-.42,0,.56},
    lead={bowLead,0,bowHeight},heading=launch.plant.yaw,wind=localAir[buoyCapacity+1,:],
    waterLevel=sum(water)/4,
    contact=landingReaction,tension=lineForce[buoyCapacity+1,:]);
  Rumoca.Simulation.Systems.Render render(nEntities=buoyCapacity+2)
    "Mark slots followed by the launch and its mounted flag. activeBuoys selects the deployed marks";
  RumPakStd.Entities.Buoy marks[buoyCapacity](id={i for i in 1:buoyCapacity},each meshId=2);
  Rumoca.Marine.Environment.MooringLoads markLoads[buoyCapacity](
    each dragArea=fill(RumPakStd.Entities.Buoy.dragArea,2),each center={0,0,(pyramidHeight-pyramidDraft)/3},
    each lead={0,0,-pyramidDraft},each heading=0);
  output Real mooringTension[buoyCapacity+1],anchorPosition[buoyCapacity+1,3],fairlead[buoyCapacity+1,3],rode[buoyCapacity+1];
  Real laid[buoyCapacity+1,2],anchorDistance[buoyCapacity+1];
  Real gateCenter[2],lineRight[2],lineUp[2],span;
  input Real externalCourse=0;
  input Real useFleetCourse=0;
  input Real fleetBuoys[buoyCapacity,10]=zeros(buoyCapacity,10)
    "Host buoy east, north, heave, roll, pitch, and their rates";
  input Real fleetCommittee[12]=zeros(12) "Host committee deck pose and twist";
  input Real coursePoints[4,2]=zeros(4,2) "Live body centers from the course simulation";
  input Real courseGateEnds[2,2]=zeros(2,2)
    "Live sighting points from the course simulation, pin then committee";
  output Real startGateEnds[2,2] "Horizontal projections of the pin apex and the committee flagstaff head, in ENU";
  Real gateVector[2],pinSightArm[3],committeeSightArm[3];
  Boolean hasExternalGate;
  function rodeLoad "Tension-only elastic rode with axial damping"
    input Real lead[3],velocity[3],length,stiffness,damping;
    output Real force[3];
    output Real tension;
  protected Real distance,unit[3];
  algorithm
    distance:=sqrt(lead*lead);
    unit:=lead/max(.001,distance);
    tension:=if distance>length then max(0,stiffness*(distance-length)+damping*(velocity*unit)) else 0;
    force:=-tension*unit;
  end rodeLoad;
  function hullAxes "World directions of forward, port and up"
    input Real yaw,roll,pitch;
    output Real axes[3,3];
  algorithm
    axes[1,:]:={cos(yaw)*cos(pitch),sin(yaw)*cos(pitch),-sin(pitch)};
    axes[2,:]:={cos(yaw)*sin(pitch)*sin(roll)-sin(yaw)*cos(roll),
      sin(yaw)*sin(pitch)*sin(roll)+cos(yaw)*cos(roll),cos(pitch)*sin(roll)};
    axes[3,:]:=cross(axes[1,:],axes[2,:]);
  end hullAxes;
  function pyramidFace "Signed plane clearance, positive outside, and index of the closest escape face"
    input Real p[3];
    output Real gap;
    output Integer face;
  protected
    constant Real slope=1.34/(2*1.75),scale=1/sqrt(1+slope^2);
    Real lateral,front,left,right,bottom;
  algorithm
    lateral:=slope*(p[3]-1.65);
    front:=(p[2]+lateral)*scale;
    left:=(.866025403784439*p[1]-.5*p[2]+lateral)*scale;
    right:=(-.866025403784439*p[1]-.5*p[2]+lateral)*scale;
    bottom:=-p[3]-.10;
    gap:=max(max(front,bottom),max(left,right));
    face:=if gap==front then 1 elseif gap==left then 2 elseif gap==right then 3 else 4;
  end pyramidFace;
  function wireMarkContact "Finite wire capsule against a convex triangular mark, in mark axes"
    input Real a[3],b[3],radius;
    output Real gap;
    output Real normal[3],arm[3] "Outward mark normal and capsule surface witness in mark axes";
  protected
    constant Real base=1.34, half=base*sqrt(3.0)/2, slope=base/(2*1.75), scale=1/sqrt(1+slope^2);
    constant Real vertex[4,3]=[0,-base,-.1;half,base/2,-.1;-half,base/2,-.1;0,0,1.65];
    constant Real face[4,3]=[0,scale,slope*scale;sqrt(3.0)/2*scale,-.5*scale,slope*scale;
      -sqrt(3.0)/2*scale,-.5*scale,slope*scale;0,0,-1];
    constant Integer edges[6,2]=[1,2;2,3;3,1;1,4;2,4;3,4];
    Real axis[3],ab[3],projection[4],pa,pb,d,norm,forward,reverse,clearance;
    Real t0,t1,h,offset;
  algorithm
    ab:=b-a; gap:=-1e9;normal:={0,0,1};
    // Face normals and wire x edge axes separate the finite segment and tetrahedron.
    // The 4 mm wire radius dilates each support interval.
    for i in 1:10 loop
      if i<=4 then axis:=face[i,:];
      else axis:=cross(ab,vertex[edges[i-4,2],:]-vertex[edges[i-4,1],:]);end if;
      norm:=sqrt(axis*axis);
      if norm>1e-10 then
        axis:=axis/norm;projection:=vertex*axis;pa:=a*axis;pb:=b*axis;
        forward:=min(pa,pb)-max(projection);
        reverse:=min(projection)-max(pa,pb);
        clearance:=max(forward,reverse)-radius;
        if clearance>gap then
          gap:=clearance;normal:=if forward>=reverse then axis else -axis;
        end if;
      end if;
    end for;
    // Clip the translated axis to find a shared contact point anywhere along the wire.
    // This also keeps a broadside contact centred instead of choosing a remote endpoint.
    t0:=0;t1:=1;
    for i in 1:4 loop
      offset:=if i==4 then .1 else 1.65*slope*scale;
      h:=offset+radius-face[i,:]*(a-gap*normal);
      d:=face[i,:]*ab;
      if d>1e-12 then t1:=min(t1,h/d);
      elseif d< -1e-12 then t0:=max(t0,h/d);end if;
    end for;
    arm:=a+max(0,min(1,(t0+t1)/2))*ab-radius*normal;
  end wireMarkContact;
  function pontoonMarkLoad "Continuous vertical sections of a Hobie hull against the inflated mark"
    input Real delta[3],boatAxes[3,3],markAxes[3,3],y;
    input Real v[3],w[3],markVelocity[3],omega[3];
    output Real load[12];
  protected
    constant Real shell=.035 "Allowance for the belly of the inflated vinyl near the waterline [m]";
    Real section[3],base[3],axis[3],arm[3],normal[3],hit[3],n[3],lever[3],boatLoad[6],reaction[3];
    Real gap,best,radius,x,force,along;
    constant Integer samples=52;
    .Rumoca.Collision.ContactPoint point;
  algorithm
    load:=zeros(12);
    if abs(delta*boatAxes[2,:]+y)>2.1 then return;end if;
    along:=-delta*boatAxes[1,:];
    axis:=markAxes*boatAxes[3,:];
    best:=.12;hit:=zeros(3);n:=zeros(3);
    // A single keel probe can select the bottom face while the topside
    // still bears on the side of the mark. Test the full keel-to-deck
    // span together, following the same tapered sections as shore contact.
    for i in 0:samples loop
      x:=Shore.pontoon[1,1]+(Shore.pontoon[12,1]-Shore.pontoon[1,1])*i/samples;
      if abs(x-along)<2.1 then
        section:=Shore.pontoonSection(x);
        radius:=min(section[1],.5*(section[2]-section[3]));
        base:=markAxes*(delta+x*boatAxes[1,:]+y*boatAxes[2,:]);
        (gap,normal,arm):=wireMarkContact(base+(section[3]+radius)*axis,
          base+(section[2]-radius)*axis,radius+shell);
        if gap<best then
          best:=gap;hit:=arm+shell*normal;n:=normal;
        end if;
      end if;
    end for;
    if best<.12 then
      arm:=transpose(markAxes)*hit-delta;
      normal:=transpose(markAxes)*n;
      lever:=arm-.5*best*normal;
      point:=.Rumoca.Collision.ContactPoint(gap=best,n=normal,armA=arm,armB=arm-best*normal);
      (boatLoad,force):=.Rumoca.Collision.predictedLinearContact(point,-delta,v,markVelocity,w,omega,
        .01,60000,2400,.18,.06,.25,.12,.03);
      reaction:=-boatLoad[1:3];
      load:=cat(1,boatLoad,reaction,cross(delta+lever,reaction));
    end if;
  end pontoonMarkLoad;
  function markContact "Racer hull and trampoline against the four faces of a triangular buoy"
    input Real delta[3],state[11],stations[7],widths[7],offset;
    input Real markRoll,markPitch,markVelocity[3],markRates[2],bowRig[4,7],wireK,wireD;
    output Real load[12];
  protected
    constant Real radius=1.34,height=1.75,draft=.10,slope=radius/(2*height),scale=1/sqrt(1+slope^2);
    constant Real faces[4,3]=[0,scale,slope*scale;sqrt(3.0)/2*scale,-.5*scale,slope*scale;
      -sqrt(3.0)/2*scale,-.5*scale,slope*scale;0,0,-1];
    .Rumoca.Collision.Material inflatable(k=6500,d=.55,mu=.18,eps=.0003,v_eps=.06);
    .Rumoca.Collision.ContactPoint point;
    Real boatAxes[3,3],markAxes[3,3],local[3],arm[3],p[3],bestArm[3],n[3];
    Real boatCenterX,boatCenterY,margin,wireA[3],wireB[3],wireArm[3],wireNormal[3];
    Real rig[5,7],rigWrench[6],lever[3],normalLoad,wireLoads[5,6],leverArms[5,3],strength[5];
    Real gap,best,x,y,z,alpha,width,v[3],w[3],omega[3],f[3],m[3],fb[3],mb[3];
    Integer panel,face,bestFace,side;
    Boolean keep;
  algorithm
    load:=zeros(12);
    if state[1]>.5 and delta*delta<(if offset>0 then 64 else 25) then
      boatAxes:=hullAxes(state[2],state[3],state[4]);
      markAxes:=hullAxes(0,markRoll,-markPitch);
      v:={state[6],state[7],state[9]};
      w:=state[10]*boatAxes[1,:]+state[11]*{-sin(state[2]),cos(state[2]),0}+{0,0,state[8]};
      omega:=markRates[1]*markAxes[1,:]-{0,markRates[2],0};
      boatCenterX:=-delta*boatAxes[1,:]; boatCenterY:=-delta*boatAxes[2,:];
      // Bounding radius of the whole tilted buoy for rejecting distant sections.
      margin:=2.13;
      if offset>0 then
        for h in 1:2 loop
          load:=load+pontoonMarkLoad(delta,boatAxes,markAxes,(3-2*h)*offset,v,w,markVelocity,omega);
        end for;
      end if;
      // The open span between the pontoons has only the raised trampoline.
      best:=0;bestArm:=zeros(3);bestFace:=1;
      for j in 0:24 loop
        panel:=min(6,1+div(j,4));alpha:=(j-4*(panel-1))/4;
        x:=(1-alpha)*stations[panel]+alpha*stations[panel+1];
        width:=(1-alpha)*widths[panel]+alpha*widths[panel+1];
        if offset>0 then x:=-1.4+(1.95/24)*j;end if;
        if abs(x-boatCenterX)<margin and (offset>0 or abs(boatCenterY)<width+margin) then
          for k in 0:(if offset>0 then 8 else 5) loop
            if offset>0 then
              y:=offset*(k/4-1);z:=.40;
            else
              side:=mod(k,3)-1;
              y:=side*width;
              z:=if k<3 then -.06 else .07;
            end if;
            arm:=x*boatAxes[1,:]+y*boatAxes[2,:]+z*boatAxes[3,:];
            p:=markAxes*(delta+arm);
            (gap,face):=pyramidFace(p);
            if gap<best then best:=gap;bestArm:=arm;bestFace:=face;end if;
          end for;
        end if;
      end for;
      if best<0 then
        n:=transpose(markAxes)*faces[bestFace,:];
        point:=.Rumoca.Collision.ContactPoint(gap=best,n=n,armA=bestArm,armB=delta+bestArm-best*n);
        (f,m,fb,mb):=.Rumoca.Collision.pairWrenches(point,v,w,markVelocity,omega,inflatable);
        load:=load+cat(1,f,m,fb,mb);
      end if;
      if offset>0 then
        rig[1:4,:]:=bowRig;
        // The bow adjusters connect the bridle pin to the foot of the live forestay.
        rig[5,:]:=cat(1,bowRig[1,4:6],bowRig[3,1:3],{min(bowRig[1,7],bowRig[3,7])});
        wireLoads:=zeros(5,6);leverArms:=zeros(5,3);strength:=zeros(5);
        for i in 1:5 loop
          if rig[i,7]>0 then
            wireA:=markAxes*(delta+transpose(boatAxes)*rig[i,1:3]);
            wireB:=markAxes*(delta+transpose(boatAxes)*rig[i,4:6]);
            (gap,wireNormal,wireArm):=wireMarkContact(wireA,wireB,rig[i,7]);
            arm:=transpose(markAxes)*wireArm-delta;
            wireNormal:=transpose(markAxes)*wireNormal;
            lever:=arm-.5*gap*wireNormal;
            point:=.Rumoca.Collision.ContactPoint(gap=gap,n=wireNormal,armA=arm,armB=arm-gap*wireNormal);
            (rigWrench,normalLoad):=.Rumoca.Collision.predictedLinearContact(point,-delta,v,markVelocity,w,omega,
              .01,wireK,wireD,.18,.06,.5,.15,.04);
            wireLoads[i,:]:=rigWrench;leverArms[i,:]:=lever;strength[i]:=normalLoad;
          end if;
        end for;
        // Both legs can bear on different parts of the mark. Collapse coincident
        // witnesses at the shared pin to the stronger contact, breaking ties by index.
        for i in 1:5 loop
          if strength[i]>0 then
            keep:=true;
            for j in 1:5 loop
              if strength[j]>strength[i] or (j<i and strength[j]==strength[i]) then
                arm:=leverArms[i,:]-leverArms[j,:];
                if arm*arm<.06^2 then keep:=false;end if;
              end if;
            end for;
            if keep then
              fb:=-wireLoads[i,1:3];mb:=cross(delta+leverArms[i,:],fb);
              load:=load+cat(1,wireLoads[i,:],fb,mb);
            end if;
          end if;
        end for;
      end if;
    end if;
  end markContact;
  function markContacts "Sample moored marks on the same collision clock"
    input Real east,north,state[11],stations[7],widths[7],offset;
    input Real markE[:],markN[size(markE,1)],pose[size(markE,1),3],velXY[size(markE,1),2],rates[size(markE,1),3],count,bowRig[4,7],wireK,wireD;
    output Real wrenches[size(markE,1),12];
  algorithm
    wrenches:=zeros(size(markE,1),12);
    for b in 1:size(markE,1) loop
      if b<=count and state[1]>.5 and (east-markE[b])^2+(north-markN[b])^2<(if offset>0 then 64 else 25) then
        wrenches[b,:]:=markContact({east-markE[b],north-markN[b],state[5]-pose[b,1]},
          state,stations,widths,offset,pose[b,2],pose[b,3],
          {velXY[b,1],velXY[b,2],rates[b,1]},rates[b,2:3],bowRig,wireK,wireD);
      end if;
    end for;
  end markContacts;
  input Real landingReaction[6] "Drone contact wrench on launch, world ENU";
  output Real deckState[12] "Origin ENU, yaw/roll/bow-up pitch, linear and angular velocity ENU";
  function elevationAt = Rumoca.Marine.Environment.elevationAt;
  function stationChop "Short-wave pressure head averaged over a buoyancy station"
    input Real modes[12,4],bearing,e,n,amplitude,k,direction,phase;
    output Real height;
  protected
    Real along,across,lee,exposure;
  algorithm
    along:=e*cos(bearing)+n*sin(bearing);
    across:=n*cos(bearing)-e*sin(bearing);
    lee:=max(0,min(1,(-amplitude*k*cos(phase)*cos(direction-bearing)-.015)/.135));
    exposure:=1-.62*lee*lee*(3-2*lee);
    height:=0;
    for i in 1:12 loop
      // A half-metre Gaussian footprint attenuates sub-station wavelengths.
      height:=height+modes[i,3]*exp(-.125*(modes[i,1]^2+modes[i,2]^2))*
        cos(modes[i,1]*along+modes[i,2]*across+modes[i,4]);
    end for;
    height:=height*exposure;
  end stationChop;
  function localWaveElevation "Sample the incident sea plus the hull wave within a smooth radial window"
    input Real total[:,:],hull[:,:],point[2],drift[2],center[2],period;
    output Real elevation;
  protected
    Real radial,blend;
  algorithm
    radial:=sqrt((point-center)*(point-center))/period;
    blend:=min(1,max(0,(radial-.35)/.14));
    elevation:=elevationAt(total,point[1]-drift[1],point[2]-drift[2],period)
      -blend^2*(3-2*blend)*elevationAt(hull,point[1]-drift[1],point[2]-drift[2],period);
  end localWaveElevation;
  function roundingApproach "Approach/departure targets and current coordinates in the mark gate frame"
    input Real position[2],mark[2],incoming[2],outgoing[2];
    output Real approach[2],departure[2],gatePosition[2];
  protected Real away[2],tangent[2],relative[2];
  algorithm
    away:=2*mark-incoming-outgoing;away:=away/max(.01,sqrt(away*away));
    tangent:={-away[2],away[1]};relative:=position-mark;
    approach:=mark+12*away-11*tangent;departure:=mark+12*away+11*tangent;
    gatePosition:={relative*away,relative*tangent};
  end roundingApproach;

  function roundingCoordinates "Course geometry as one coordinate array"
    input Real position[2],mark[2],incoming[2],outgoing[2];
    output Real result[3,2];
  protected
    Real approach[2],departure[2],localPosition[2];
  algorithm
    (approach,departure,localPosition) := roundingApproach(position, mark, incoming, outgoing);
    result := {approach,departure,localPosition};
  end roundingCoordinates;
  function passedToPort "Cross the outside angle bisector counterclockwise"
    input Real previous[2],position[2],mark[2],incoming[2],outgoing[2],limit;
    output Boolean crossedGate;
  protected
    Real outside[2],before[2],after[2],oldSide,newSide,portion,distance;
  algorithm
    outside:=2*mark-incoming-outgoing;
    outside:=outside/max(1e-9,sqrt(outside*outside));
    before:=previous-mark;
    after:=position-mark;
    oldSide:=outside[1]*before[2]-outside[2]*before[1];
    newSide:=outside[1]*after[2]-outside[2]*after[1];
    crossedGate:=false;
    if oldSide<=0 and newSide>0 then
      portion:=-oldSide/(newSide-oldSide);
      distance:=outside*((1-portion)*before+portion*after);
      crossedGate:=distance>.70 and distance<=limit;
    end if;
  end passedToPort;
  function coursePoint "Position of a buoy or the committee deck"
    input Real points[:,:],index;
    output Real point[2];
  algorithm
    point:=points[min(size(points,1),max(1,integer(index))),:];
  end coursePoint;
  function legGeometry
    input Real points[:,:],leg[3];
    output Real point[2];
  algorithm
    point:=coursePoint(points,leg[2]);
    if leg[1]==2 then point:=.5*(point+coursePoint(points,leg[3]));end if;
  end legGeometry;
  function legDirection
    input Real position[2],mark[2],incoming[2],outgoing[2],side;
    output Real approach[2],exit[2],gate[2];
  protected
    Real away[2],tangent[2],entryLine[2],nextLine[2],relative[2];
  algorithm
    entryLine:=mark-incoming;nextLine:=mark-outgoing;
    away:=entryLine/max(.01,sqrt(entryLine*entryLine))+nextLine/max(.01,sqrt(nextLine*nextLine));
    if away*away<1e-4 then away:=side*{entryLine[2],-entryLine[1]};end if;
    away:=away/max(.01,sqrt(away*away));
    tangent:=side*{-away[2],away[1]};relative:=position-mark;
    approach:=mark+12*away-11*tangent;exit:=mark+12*away+11*tangent;
    gate:={relative*away,relative*tangent};
  end legDirection;
  function routeCrossing
    input Real prior[2],position[2],points[:,:],leg[3],before[2],after[2],radius;
    input Boolean active;
    output Boolean crossed;
  protected
    Real left[2],right[2],direction[2],normal[2],oldSide,newSide,portion,intersection[2],delta[2],
      unusedEntry[2],unusedExit[2],oldGate[2],newGate[2];
  algorithm
    crossed:=false;
    if not active then return;end if;
    left:=coursePoint(points,leg[2]);
    if leg[1]==2 then
      right:=coursePoint(points,leg[3]);direction:=right-left;
      normal:={-direction[2],direction[1]};
      oldSide:=(prior-left)*normal;newSide:=(position-left)*normal;
      if oldSide<=0 and newSide>0 then
        portion:=-oldSide/(newSide-oldSide);
        intersection:=prior+portion*(position-prior);
        delta:=intersection-left;
        crossed:=delta*direction>=0 and delta*direction<=direction*direction;
      end if;
    else
      (unusedEntry,unusedExit,oldGate):=legDirection(prior,left,before,after,leg[1]);
      (unusedEntry,unusedExit,newGate):=legDirection(position,left,before,after,leg[1]);
      if oldGate[2]<=0 and newGate[2]>0 then
        portion:=-oldGate[2]/(newGate[2]-oldGate[2]);
        crossed:=oldGate[1]+portion*(newGate[1]-oldGate[1])>.70 and oldGate[1]+portion*(newGate[1]-oldGate[1])<=radius;
      end if;
    end if;
  end routeCrossing;
  function routeGeometry
    input Real position[2],points[:,:],route[:,:],length,leg,start[2],finish[2];
    output Real target[2],entry[2],exit[2],gate[2];
  protected
    Integer k,n;
    Real current[3],before[2],after[2],gateVector[2];
  algorithm
    target:=zeros(2);entry:=zeros(2);exit:=zeros(2);gate:=zeros(2);
    if length<1 then return;end if;
    n:=size(route,1);k:=min(n,max(1,integer(leg)));
    current:=route[k,:];
    target:=legGeometry(points,current);
    if current[1]>1.5 then
      gateVector:=coursePoint(points,current[3])-coursePoint(points,current[2]);
      entry:=target+15*{-gateVector[2],gateVector[1]}/max(.01,sqrt(gateVector*gateVector));
      exit:=entry;
    else
      before:=if k<=1 then start else legGeometry(points,route[k-1,:]);
      after:=if k>=length then finish else legGeometry(points,route[min(n,k+1),:]);
      (entry,exit,gate):=legDirection(position,target,before,after,current[1]);
    end if;
  end routeGeometry;

  function routeCoordinates "Course geometry as one coordinate array"
    input Real position[2],points[:,:],route[:,:],length,leg,start[2],finish[2];
    output Real result[4,2];
  protected
    Real target[2],approach[2],departure[2],localPosition[2];
  algorithm
    (target,approach,departure,localPosition) := routeGeometry(position, points, route, length, leg, start, finish);
    result := {target,approach,departure,localPosition};
  end routeCoordinates;
  function nearHullElevation "Sample the bound wake in the same coordinates as the water surface"
    input Real sources[14,6],pose[4],velocity[2],point[2];
    output Real elevation;
  protected
    Real relative[2];
  algorithm
    relative:=point-pose[1:2];
    elevation:=if (abs(pose[3])+abs(pose[4]))>.5 and relative*relative<3.8^2 then
      Rumoca.Marine.Environment.BowWavePatch.potentialHead(relative*pose[3:4],relative*{-pose[4],pose[3]},velocity,sources) else 0;
  end nearHullElevation;
  output Real countdown,nextStart "Seconds to the next signal, and that signal on the UTC clock";
  output Real pilotTarget[2] "Approach, round to port, and cross the finish";
  discrete output Integer stage(start=0,fixed=true) "0 prestart, 1 start open, 2/3 marks, 4 finish, 5 finished";
  discrete Boolean roundingReady(start=false,fixed=true);
  Real markApproach[2],markDeparture[2],markPosition[2],roundingData[3,2];
  discrete output Integer courseLeg(start=1,fixed=true);
  output Real finishGateEnds[2,2],finishCenter[2],finishUp[2],courseActiveTarget[2];
  Real points[buoyCapacity+1,2],legTarget[2],routeApproach[2],routeExit[2],routePosition[2],routeData[4,2];
  Real finishVector[2],finishSpan,finishAcross,finishAlong;
  discrete Real lastFinishAcross(start=0,fixed=true),lastFinishAlong(start=0,fixed=true);
  discrete Boolean legCross(start=false,fixed=true);
  discrete output Real elapsed(start=0,fixed=true);
  discrete output Real lapTime(start=0,fixed=true) "Time from the boat crossing the start until it crosses the finish";
  discrete output Real earlyStart(start=0,fixed=true) "One when the whole hull must return to the prestart side";
  discrete output Real finishUtc(start=0,fixed=true);
  output Real heatStart "Scheduled start of the scored heat";
  discrete Real crossed(start=0,fixed=true);
  Real along,across,frontAlong,sternAlong;
  Real axes[3,3],projectedFore,projectedPort;
  discrete Real lastAcross(start=0,fixed=true),lastFront(start=0,fixed=true),lastStern(start=0,fixed=true),lastUtc(start=0,fixed=true);
  discrete Real heat(start=-1,fixed=true),started(start=0,fixed=true);
  discrete Boolean startReady(start=false,fixed=true);
  discrete Real lastPosition[2](each start=0,each fixed=true);
  Real fleetHeat;
  discrete Real startFraction,finishFraction,startedUtc,finishedUtc,lastSchedule(start=0,fixed=true);
  discrete Boolean startCross,finishCross,scheduleChanged;
  Real mooringPoint[buoyCapacity+1,3],localDeck[12],localBuoyEast[buoyCapacity],localBuoyNorth[buoyCapacity];
  Real activeMark[buoyCapacity];
  Rumoca.Simulation.Core.RenderedPort displayedMarks[buoyCapacity],displayedLaunch
    "Presentation poses after applying the selected course and fleet state";
equation
  activeBuoys=if (buoyCapacity>3 and courseBuoyCount>.5) then courseBuoyCount else 3;
  for b in 1:buoyCapacity loop
    activeMark[b]=if noEvent(b<=activeBuoys) then 1 else 0;
    laid[b,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then courseLayout[b,:] else {laidE[min(b,3)],laidN[min(b,3)]};
  end for;
  laid[buoyCapacity+1,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then courseLayout[buoyCapacity+1,:] else {laidE[4],laidN[4]};
  committeeEast=deckState[1];
  committeeNorth=deckState[2];
  launchPose={deckState[3],deckState[5],deckState[6]};
  connect(launch.rendered,flag.mount);
  connect(displayedLaunch,render.entities[buoyCapacity+1]);
  connect(flag.rendered,render.entities[buoyCapacity+2]);
  connect(launch.shell,launchLoads.shell);
  localDeck=cat(1,if externalCourse>.5 then coursePoints[4,:] else launch.shell.position[1:2],
    {launch.plant.z,launch.plant.yaw,launch.plant.roll,-launch.plant.pitch},launch.shell.velocity,launch.shell.spin);
  deckState=useFleetCourse*fleetCommittee+(1-useFleetCourse)*localDeck;
  displayedLaunch.id=launch.id;
  displayedLaunch.meshId=launch.meshId;
  displayedLaunch.pose.r=deckState[1:3];
  displayedLaunch.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(deckState[4],deckState[6],deckState[5]);
  displayedLaunch.nLinks=0;
  mooringPoint[buoyCapacity+1,:]=launchLoads.fairlead;
  leadVelocity[buoyCapacity+1,:]=launchLoads.velocity;
  fairlead[buoyCapacity+1,:]=(useFleetCourse*(fleetCommittee[1:3]+
    transpose(hullAxes(fleetCommittee[4],fleetCommittee[5],-fleetCommittee[6]))*{bowLead,0,bowHeight})+(1-useFleetCourse)*(mooringPoint[buoyCapacity+1,:]));
  for i in 1:buoyCapacity+1 loop
    anchorDistance[i]=anchorReach[if i==buoyCapacity+1 then 4 else min(i,3)];
    anchorPosition[i,1:2]=laid[i,:]+anchorDistance[i]*{upE,upN};
    anchorPosition[i,3]=if (buoyCapacity>3 and courseBuoyCount>.5) then Shore.seabed(anchorPosition[i,1],anchorPosition[i,2])
      else anchorBed[if i==buoyCapacity+1 then 4 else min(i,3)];
    rode[i]=if (buoyCapacity>3 and courseBuoyCount>.5) then sqrt((anchorDistance[i]-(if i==buoyCapacity+1 then bowLead else 0))^2+
      ((if i==buoyCapacity+1 then bowHeight else -pyramidDraft)-anchorPosition[i,3])^2)+
      (if i==buoyCapacity+1 then .45 else .25) else defaultRode[if i==buoyCapacity+1 then 4 else min(i,3)];
    (lineForce[i,:],mooringTension[i])=rodeLoad(mooringPoint[i,:]-anchorPosition[i,:],
      leadVelocity[i,:],
      rode[i],if i==buoyCapacity+1 then 4200 else 1300,if i==buoyCapacity+1 then 440 else 95);
  end for;
  buoyEast=useFleetCourse*fleetBuoys[:,1]+(1-useFleetCourse)*localBuoyEast;
  buoyNorth=useFleetCourse*fleetBuoys[:,2]+(1-useFleetCourse)*localBuoyNorth;
  markPose=(useFleetCourse*(fleetBuoys[:,3:5])+(1-useFleetCourse)*(buoyState));
  racerLoad={sum(markWrench[:,k]) for k in 1:6};
  // Hold both sides of each contact through the same 10 ms integration step.
  when sample(0,.01) then
    markWrench=markContacts(east,north,racerState,hullStations,hullWidths,hullOffset,
      buoyEast,buoyNorth,markPose,
      (useFleetCourse*(fleetBuoys[:,6:7])+(1-useFleetCourse)*(markVelocity)),
      (useFleetCourse*(fleetBuoys[:,8:10])+(1-useFleetCourse)*(buoySpeed)),activeBuoys,racerBowRig,rigMarkStiffness,rigMarkDamping);
  end when;
  for b in 1:buoyCapacity loop
    connect(displayedMarks[b],render.entities[b]);
    displayedMarks[b].id=marks[b].id;
    displayedMarks[b].meshId=marks[b].meshId;
    displayedMarks[b].pose.r={buoyEast[b],buoyNorth[b],markPose[b,1]};
    displayedMarks[b].pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(0,markPose[b,3],markPose[b,2]);
    displayedMarks[b].nLinks=0;
    connect(marks[b].shell,markLoads[b].shell);
    marks[b].origin=laid[b,:];
    marks[b].enabled=activeMark[b];
    marks[b].current=mooringCurrent;
    marks[b].water=(1-fraction)*lastBuoyWater[b,:]+fraction*buoyWater[b,:];
    marks[b].waterRate=(buoyWater[b,:]-lastBuoyWater[b,:])/.1;
    markLoads[b].wind=localAir[b,:];
    markLoads[b].waterLevel=sum(marks[b].water)/3;
    markLoads[b].contact=markWrench[b,7:12];
    markLoads[b].tension=lineForce[b,:];
    markVelocity[b,:]=marks[b].velocity;
    buoyState[b,:]=marks[b].pose;
    buoySpeed[b,:]=marks[b].rates;
    mooringPoint[b,:]=markLoads[b].fairlead;
    leadVelocity[b,:]=markLoads[b].velocity;
    fairlead[b,:]=useFleetCourse*({buoyEast[b],buoyNorth[b],markPose[b,1]}+
      transpose(hullAxes(0,markPose[b,2],-markPose[b,3]))*{0,0,-pyramidDraft})+(1-useFleetCourse)*mooringPoint[b,:];
  end for;
  fraction=min(1,max(0,(time-stamp)/.1));
  for k in 1:4 loop
    stationE[k]=laid[buoyCapacity+1,1]+launch.plant.stationSamplePointsENU[k,1];
    stationN[k]=laid[buoyCapacity+1,2]+launch.plant.stationSamplePointsENU[k,2];
    // The Whaler plant owns the 10 Hz station sampler.
    water[k]=tide+elevationAt(backgroundTile,stationE[k],stationN[k],64)
        +stationChop(windSea,windSeaBearing,stationE[k],stationN[k],swellHeight,swellK,swellBearing,
          swellK*(stationE[k]*cos(swellBearing)+stationN[k]*sin(swellBearing))-swellOmega*(time+seaClockOffset))
        +localWaveElevation(wakeTile,hullWaveTile,{stationE[k],stationN[k]},{driftEast,driftNorth},{east,north},64)
        +nearHullElevation(bowSources,bowFrame,bowSpeed,{stationE[k],stationN[k]})
        +swellHeight*sin(swellK*(stationE[k]*cos(swellBearing)+stationN[k]*sin(swellBearing))-swellOmega*(time+seaClockOffset));
  end for;
  when sample(0,.1) then
    for b in 1:buoyCapacity loop
      for j in 1:3 loop
        buoyWater[b,j]=if b>activeBuoys then 0 else tide+elevationAt(backgroundTile,localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j],64)
          +stationChop(windSea,windSeaBearing,localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j],swellHeight,swellK,swellBearing,
            swellK*((localBuoyEast[b]+bx[j])*cos(swellBearing)+(localBuoyNorth[b]+by[j])*sin(swellBearing))-swellOmega*(time+seaClockOffset))
          +localWaveElevation(wakeTile,hullWaveTile,{localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j]},{driftEast,driftNorth},{east,north},64)
          +nearHullElevation(bowSources,bowFrame,bowSpeed,{localBuoyEast[b]+bx[j],localBuoyNorth[b]+by[j]})
          +swellHeight*sin(swellK*((localBuoyEast[b]+bx[j])*cos(swellBearing)+(localBuoyNorth[b]+by[j])*sin(swellBearing))-swellOmega*(time+seaClockOffset));
      end for;
    end for;
    lastBuoyWater=if initial() then buoyWater else pre(buoyWater);
    stamp=time;
  end when;
  for b in 1:buoyCapacity loop
    localBuoyEast[b]=if externalCourse>.5 and b<=3 then coursePoints[min(b,3),1] else marks[b].shell.position[1];
    localBuoyNorth[b]=if externalCourse>.5 and b<=3 then coursePoints[min(b,3),2] else marks[b].shell.position[2];
  end for;
  pinEast=buoyEast[1];pinNorth=buoyNorth[1];
  markEast=buoyEast[2:3];markNorth=buoyNorth[2:3];
  // A sighting point moves horizontally as its hull pitches or rolls.
  pinSightArm=transpose(hullAxes(0,markPose[1,2],-markPose[1,3]))*{0,0,pyramidHeight-pyramidDraft};
  committeeSightArm=transpose(hullAxes(deckState[4],deckState[5],-deckState[6]))*{committeeMastX,0,committeeMastTop};
  hasExternalGate=noEvent(externalCourse>.5 and
    (courseGateEnds[2,:]-courseGateEnds[1,:])*(courseGateEnds[2,:]-courseGateEnds[1,:])>.01);
  startGateEnds[1,:]=if hasExternalGate then courseGateEnds[1,:] else
    {pinEast,pinNorth}+(if externalCourse>.5 then zeros(2) else pinSightArm[1:2]);
  startGateEnds[2,:]=if hasExternalGate then courseGateEnds[2,:] else
    {committeeEast,committeeNorth}+(if externalCourse>.5 then zeros(2) else committeeSightArm[1:2]);
  gateCenter=.5*(startGateEnds[1,:]+startGateEnds[2,:]);
  gateVector=startGateEnds[2,:]-startGateEnds[1,:];
  span=max(.01,sqrt(gateVector*gateVector));
  points[1:buoyCapacity,1]=buoyEast;
  points[1:buoyCapacity,2]=buoyNorth;
  points[buoyCapacity+1,:]=deckState[1:2];
  finishGateEnds[1,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then coursePoint(points,courseFinish[1]) else startGateEnds[2,:];
  finishGateEnds[2,:]=if (buoyCapacity>3 and courseBuoyCount>.5) then coursePoint(points,courseFinish[2]) else startGateEnds[1,:];
  finishCenter=if (buoyCapacity>3 and courseBuoyCount>.5) then .5*(finishGateEnds[1,:]+finishGateEnds[2,:]) else gateCenter;
  finishVector=finishGateEnds[2,:]-finishGateEnds[1,:];
  finishSpan=if (buoyCapacity>3 and courseBuoyCount>.5) then max(.01,sqrt(finishVector*finishVector)) else span;
  finishUp=if (buoyCapacity>3 and courseBuoyCount>.5) then {finishVector[2],-finishVector[1]}/finishSpan else lineUp;
  finishAcross=if (buoyCapacity>3 and courseBuoyCount>.5) then ({east,north}-finishCenter)*finishVector/(finishSpan*finishSpan) else -across;
  finishAlong=if (buoyCapacity>3 and courseBuoyCount>.5) then ({east,north}-finishCenter)*finishUp+(if racerState[1]>.5 then
    min({hullStations[i]*(axes[1,1:2]*finishUp)-(hullOffset+hullWidths[i])*abs(axes[2,1:2]*finishUp) for i in 1:7}) else 0)
    else sternAlong;
  // A build with only the triangle's three marks has no course to route; the compiler drops this branch.
  if buoyCapacity>3 then
    routeData=routeCoordinates({east,north},points,courseRoute,courseLength,courseLeg,gateCenter,finishCenter);
  else
    routeData=zeros(4,2);
  end if;
  legTarget=routeData[1,:];
  routeApproach=routeData[2,:];
  routeExit=routeData[3,:];
  routePosition=routeData[4,:];
  courseActiveTarget=if (buoyCapacity>3 and courseBuoyCount>.5) then legTarget else
    if stage==2 then {markEast[1],markNorth[1]} else {markEast[2],markNorth[2]};
  lineRight=gateVector/span;
  lineUp={-lineRight[2],lineRight[1]};
  along=({east,north}-gateCenter)*lineUp;
  across=({east,north}-gateCenter)*lineRight/span;
  axes=hullAxes(racerState[2],racerState[3],racerState[4]);
  projectedFore=axes[1,1:2]*lineUp;
  projectedPort=axes[2,1:2]*lineUp;
  frontAlong=along+(if racerState[1]>.5 then
    max({hullStations[i]*projectedFore+(hullOffset+hullWidths[i])*abs(projectedPort) for i in 1:7}) else 0);
  sternAlong=along+(if racerState[1]>.5 then
    min({hullStations[i]*projectedFore-(hullOffset+hullWidths[i])*abs(projectedPort) for i in 1:7}) else 0);
  roundingData=roundingCoordinates({east,north},
    if stage==2 then {markEast[1],markNorth[1]} else {markEast[2],markNorth[2]},
    if stage==2 then gateCenter else {markEast[1],markNorth[1]},
    if stage==2 then {markEast[2],markNorth[2]} else gateCenter);
  markApproach=roundingData[1,:];
  markDeparture=roundingData[2,:];
  markPosition=roundingData[3,:];
  pilotTarget=if (buoyCapacity>3 and courseBuoyCount>.5) and stage==2 then
      (if roundingReady then routeExit else routeApproach)
    elseif (buoyCapacity>3 and courseBuoyCount>.5) and stage==4 then finishCenter+(if finishAlong<0 and abs(finishAcross)>.4 then 15 else -14)*finishUp
    elseif stage==2 or stage==3 then (if roundingReady then markDeparture else markApproach)
    else gateCenter+lineUp*(if stage==1 and earlyStart<.5 then 14
      elseif stage==4 and along<0 and abs(across)>.4 then 15 else -14);
  fleetHeat=raceStart+floor((utc-raceStart)/300)*300;
  nextStart=if utc<raceStart then raceStart else fleetHeat+300;
  countdown=nextStart-utc;
  heatStart=if stage>=2 then started else max(raceStart,fleetHeat);
  when sample(0,.05) then
    lastSchedule=raceStart;
    scheduleChanged=abs(raceStart-pre(lastSchedule))>.5;
    startFraction=-pre(lastFront)/max(1e-8,frontAlong-pre(lastFront));
    finishFraction=if (buoyCapacity>3 and courseBuoyCount>.5) then pre(lastFinishAlong)/max(1e-8,pre(lastFinishAlong)-finishAlong)
      else pre(lastStern)/max(1e-8,pre(lastStern)-sternAlong);
    startedUtc=pre(lastUtc)+min(1,max(0,startFraction))*(utc-pre(lastUtc));
    finishedUtc=pre(lastUtc)+min(1,max(0,finishFraction))*(utc-pre(lastUtc));
    startCross=not initial() and pre(startReady) and pre(lastFront)<=0 and frontAlong>0
      and abs(pre(lastAcross)+startFraction*(across-pre(lastAcross)))<.5
      and startedUtc>=max(fleetHeat,raceStart);
    finishCross=not initial() and (if (buoyCapacity>3 and courseBuoyCount>.5) then pre(lastFinishAlong)>=0 and finishAlong<0
      and abs(pre(lastFinishAcross)+finishFraction*(finishAcross-pre(lastFinishAcross)))<.5 else pre(lastStern)>=0 and sternAlong<0
      and abs(pre(lastAcross)+finishFraction*(across-pre(lastAcross)))<.5);
    legCross=if buoyCapacity<=3 then false else routeCrossing(pre(lastPosition),{east,north},points,
      courseRoute[min(legCapacity,max(1,pre(courseLeg))),:],
      if pre(courseLeg)<=1 then gateCenter else legGeometry(points,courseRoute[max(1,pre(courseLeg)-1),:]),
      if pre(courseLeg)>=courseLength then finishCenter else legGeometry(points,courseRoute[min(legCapacity,pre(courseLeg)+1),:]),zone,(buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==2);
    courseLeg=if scheduleChanged or pre(stage)<=1 or (pre(stage)==5 and fleetHeat>pre(heat)) then 1
      elseif legCross and pre(courseLeg)<courseLength then pre(courseLeg)+1 else pre(courseLeg);
    heat=fleetHeat;
    stage=if scheduleChanged then (if utc<raceStart then 0 else 1)
          elseif utc<raceStart then 0
          elseif fleetHeat>pre(heat) and pre(heat)>=0 and (pre(stage)<=1 or pre(stage)==5) then (if startCross then 2 else 1)
          elseif pre(stage)==1 and startCross then 2
          elseif (buoyCapacity>3 and courseBuoyCount>.5) and legCross and pre(courseLeg)>=courseLength then 4
          elseif not (buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==2 and passedToPort(pre(lastPosition),{east,north},{markEast[1],markNorth[1]},
            gateCenter,{markEast[2],markNorth[2]},zone) then 3
          elseif not (buoyCapacity>3 and courseBuoyCount>.5) and pre(stage)==3 and passedToPort(pre(lastPosition),{east,north},{markEast[2],markNorth[2]},
            {markEast[1],markNorth[1]},gateCenter,zone) then 4
          elseif pre(stage)==5 and finishAllowed<.5 then 4
          elseif pre(stage)==4 and finishCross and finishAllowed>.5 then 5 else pre(stage);
    startReady=frontAlong<=0;
    earlyStart=if stage<2 and not startReady then 1 else 0;
    // Keep the departure target through the crossing. A miss outside the
    // scored segment sends the pilot back to the approach side for another try.
    roundingReady=if stage<>pre(stage) or courseLeg<>pre(courseLeg) or (stage<>2 and stage<>3) then false
      elseif (buoyCapacity>3 and courseBuoyCount>.5) then (if routePosition[2]<-5 and routePosition[1]>8 and routePosition[1]<zone-2 then true
        elseif routePosition[2]>1 and (routePosition[1]<.70 or routePosition[1]>zone) then false else pre(roundingReady))
      elseif markPosition[2]<-5 and markPosition[1]>8 and markPosition[1]<zone-2 then true
      elseif markPosition[2]>1 and (markPosition[1]<.70 or markPosition[1]>zone) then false
      else pre(roundingReady);
    started=if stage==2 and pre(stage)<>2 then max(fleetHeat,raceStart) else pre(started);
    finishUtc=if stage<>5 then 0 elseif pre(stage)<>5 then finishedUtc else pre(finishUtc);
    elapsed=if stage==5 then finishUtc-started elseif stage>=2 then utc-started else 0;
    crossed=if scheduleChanged then 0 elseif stage==2 and pre(stage)<>2 then startedUtc else pre(crossed);
    lapTime=if stage==5 then finishUtc-crossed elseif stage>=2 then utc-crossed else 0;
    lastAcross=across;
    lastFront=frontAlong;
    lastStern=sternAlong;
    lastFinishAlong=finishAlong;lastFinishAcross=finishAcross;
    lastUtc=utc;
    lastPosition={east,north};
  end when;
end RegattaBase;
