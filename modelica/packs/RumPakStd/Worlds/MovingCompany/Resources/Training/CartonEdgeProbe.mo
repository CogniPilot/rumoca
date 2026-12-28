// SPDX-License-Identifier: Apache-2.0
within ;
package CartonEdgeProbe "Pre-training comparison of stair edge contact approximations"
  function reaction "Compare box overlap with the reaction of the ECS compound carton"
    import C = Rumoca.Collision;
    import Course = RumPakStd.Worlds.MovingCompany;
    import G = RumPakStd.Worlds.MovingCompany.CartonGeometry;
    input Real dims[3]=Course.Layout.cartonSize;
    input Real pitchDeg=12 "Positive raises the leading edge";
    input Real penetration(unit="m")=.02 "Height of nosing above the centre of the base";
    input Real yawDeg=0 "In-plane rotation before tilting the box";
    input Integer method(min=1,max=3)=3 "1 corners, 2 corners plus inset rails, 3 live carton";
    input Real inset(unit="m")=.0015;
    output Real result[3] "Separating-axis gap in m, east force in N and upward force in N";
  protected
    Real liveAxes[G.count,3,3];
    Real bodyToShape[12,3,3],corners[8,3],sphere[8,3];
    Integer k;
    Real radius;
    constant Real staticAxes[2,3,3]={G.axes,G.axes};
    Real r=.025 "Radius of trial inset support capsules";
    Real edge[4,3],ext[4,3];
    Real shapes[G.count,6],step[7],axes[3,3],center[3],hit[7];
    Real c,s,u,v,f[1,3],torque[1,3],queries;
  algorithm
    shapes:=G.shapes(dims);
    step:=Course.Flight.steps[1,:];
    c:=cos(pitchDeg*Modelica.Constants.pi/180);
    s:=sin(pitchDeg*Modelica.Constants.pi/180);
    u:=cos(yawDeg*Modelica.Constants.pi/180);
    v:=sin(yawDeg*Modelica.Constants.pi/180);
    axes:=[u*c,v,u*s;-v*c,u,-v*s;-s,0,c];
    center:={step[1]-step[4],step[2],step[3]+step[6]-penetration}+axes[3,:]*(dims[3]/2);
    hit:=C.orientedBoxSupport(center,dims/2,axes,step[1:3],step[4:6],G.axes);
    k:=0;
    radius:=min(.012,min(dims)/6);
    for i in -1:2:1 loop
      for j in -1:2:1 loop
        for l in -1:2:1 loop
          k:=k+1;
          corners[k,:]:={i,j,l}.*(dims/2-fill(radius,3));
          sphere[k,:]:={radius,0,0};
        end for;
      end for;
    end for;
    for j in 1:12 loop
      bodyToShape[j,:,:]:=if j<=10 then G.axes else [0.,1,0;-1,0,0;0,0,1];
    end for;
    for j in 1:2 loop
      edge[j,:]:={0,(2*j-3)*(dims[2]/2-r-inset),-dims[3]/2+r+inset};
      edge[2+j,:]:={(2*j-3)*(dims[1]/2-r-inset),0,-dims[3]/2+r+inset};
      ext[j,:]:={r,dims[1]/2-r-inset,0};
      ext[2+j,:]:={r,dims[2]/2-r-inset,0};
    end for;
    if method==3 then
      for i in 1:G.count loop
        liveAxes[i,:,:]:=G.axes;
      end for;
      (f,torque,queries):=C.worldWrenches({center},{{u*c,v,u*s,-v*c,u,-v*s,-s,0,c}},zeros(1,3),zeros(1,3),
        G.kind,fill(1,G.count),shapes[:,1:3],liveAxes,shapes[:,4:6],
        fill(1,G.count),G.group,{C.ShapeKind.Box,C.ShapeKind.Plane},{step[1:3],zeros(3)},staticAxes,
        {step[4:6],zeros(3)},fill(1,2),fill(1,2),{1e5},{12.},{.8},{.0001},{.01},G.mask,fill(true,1,1));
    else
      // Both approximations exclude the shell panels already ignored by the scenery mask.
      (f,torque,queries):=C.worldWrenches({center},{{u*c,v,u*s,-v*c,u,-v*s,-s,0,c}},zeros(1,3),zeros(1,3),
        cat(1,fill(C.ShapeKind.Sphere,8),fill(C.ShapeKind.Capsule,4)),fill(1,12),cat(1,corners,edge),
        bodyToShape,cat(1,sphere,ext),fill(1,12),cat(1,fill(3,8),fill(if method==2 then 3 else 2,4)),
        {C.ShapeKind.Box,C.ShapeKind.Plane},{step[1:3],zeros(3)},staticAxes,
        {step[4:6],zeros(3)},fill(1,2),fill(1,2),{1e5},{12.},{.8},{.0001},{.01},G.mask,fill(true,1,1));
    end if;
    result:={hit[1],f[1,1],f[1,3]};
  end reaction;

  function sweep "Compare three ECS reactions against separating-axis overlap on the first tread alone"
    input Real sizes[:,3];
    input Real inset(unit="m")=.0015;
    input Boolean validation=false "Use separate pitch and yaw angles";
    output Integer positive[4,3] "Number of upward reactions above 1 N by test depth and method";
    output Real flat[3] "One millimetre overlap on a flat base";
    output Real example[3,3] "Twelve degree reference test";
  protected
    Real overlap[4]={-.010,.0005,.003,.020};
    Real measured[3];
    Integer samples=9*size(sizes,1);
  algorithm
    positive:=fill(0,4,3);
    for j in 1:3 loop
      measured:=reaction(sizes[1,:],0,.001,0,j,inset);
      flat[j]:=measured[3];
      example[j,:]:=reaction(sizes[1,:],12,.02,0,j,inset);
      for i in 1:size(sizes,1) loop
        for p in 1:3 loop
          for heading in 0:2 loop
            for k in 1:4 loop
              measured:=reaction(sizes[i,:],if validation then 4*p+3 else 6*p,
                overlap[k],if validation then 22+59*heading else 45*heading,j,inset);
              assert(measured[1]*overlap[k]<0,"Test placement is inconsistent with separating axes");
              if measured[3]>1 then
                positive[k,j]:=positive[k,j]+1;
              end if;
            end for;
          end for;
        end for;
      end for;
    end for;
    assert(positive[1,3]==0 and min(positive[2:4,3])==samples,
      "Carton stair contacts must reject every clearance test and support every penetration");
    assert(abs(flat[3]-flat[1])<1e-6,"The half-supported flat control changed stiffness");
  end sweep;

  model Cases "Three contact representations over identical placements"
    parameter Real inset(unit="m")=.0015;
    parameter Boolean validation=false;
    output Integer positive[4,3];
    output Real flat[3],example[3,3];
  equation
    (positive,flat,example)=sweep(RumPakStd.Worlds.MovingCompany.Layout.cartonSizes,inset,validation);
  end Cases;
  model HeldOut "Separate orientations, same carton sizes and overlap depths"
    extends Cases(validation=true);
  end HeldOut;
end CartonEdgeProbe;
