// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
package MarkContact "Paired contact of sails, hulls and moored marks"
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
      boatAxes:=HullContact.hullAxes(state[2],state[3],state[4]);
      markAxes:=HullContact.hullAxes(0,markRoll,-markPitch);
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
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Marine.Sailing.MarkContact.markContacts\">markContacts</a>
samples moored marks together. Use a common row order for east and north locations,
pose, planar velocity and angular rates. Each mark has a row of 12 load components.
The function initializes the array to zero before evaluating the active marks.</p>
</html>"));
end MarkContact;
