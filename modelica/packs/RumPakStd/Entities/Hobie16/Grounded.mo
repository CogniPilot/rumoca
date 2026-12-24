within RumPakStd.Entities.Hobie16;
model Grounded "Hobie 16 with dry contact and a wind-driven rig"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends RumPakStd.Systems.GroundPlacement(
    rendered(final maxLinks=2),
    mass=205, ixx=187, iyy=292, izz=315,
    support=[-1.4,-1.02,-0.37; 1.4,-1.02,-0.37; -1.4,1.02,-0.37; 1.4,1.02,-0.37;
      -2.84,-1.02,-0.55; -2.84,1.02,-0.55]);
  output Real placementBox[7]=cat(1,p+R*{-0.15,0,-0.12},{2.75,1.25,0.45,atan2(R[2,1],R[1,1])})
    "Plan-view footprint from the bows to the deployed rudders";
  output Real sailAngle[2](each unit="rad",each start=0,each fixed=true)
    "Main and jib rotation from their authored rest position";
protected
  constant Real pivot[2,3]=[0.381,0,0.97; 2.174,0,0.93]
    "Mast and forestay pivots in the rigged GLB";
  constant Real axis[2,3]=[-0.1117,0,0.9937; -0.4320,0,0.9019]
    "Upward rake of the mast and forestay";
  constant Real response[2]={0.65,0.43};
  constant Real limit[2]={0.29,0.24} "Sheet-limited travel from the rest position";
  Real air[2,3];
  Real localRotation[2,4];
initial equation
  assert(false, "The Hobie 16 is on dry ground. The water-coupled sailing model is inactive.", AssertionLevel.warning);
equation
  rendered.nLinks = 2;
  for i in 1:2 loop
    air[i,:] = transpose(R)*(world.air(p+R*pivot[i,:],time,worldData)-v_w);
    der(sailAngle[i]) = (-limit[i]*tanh(air[i,2]/4)-sailAngle[i])/response[i];
    localRotation[i,:] = cat(1,{cos(sailAngle[i]/2)},axis[i,:]*sin(sailAngle[i]/2));
    rendered.linkPose[i,:] = cat(1,p+R*pivot[i,:],Quat.product(rendered.pose.q,Quat.normalize(localRotation[i,:])));
  end for;
  annotation(Documentation(info="<html><p>Uses rigid-body gravity and hull
    contact. Choose <a href=\"modelica://RumPakStd.Entities.Hobie16.System\">System</a>
    for the water-coupled sailing model.</p></html>"));
end Grounded;
