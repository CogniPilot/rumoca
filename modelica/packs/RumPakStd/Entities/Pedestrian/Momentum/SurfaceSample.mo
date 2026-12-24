within RumPakStd.Entities.Pedestrian.Momentum;
model SurfaceSample "Evaluate one bind-space body, joint or garment point in the Y-up, metre-scale art frame"
  input Real identity[nIdentity]=zeros(nIdentity), expression[nExpression]=zeros(nExpression);
  input Real directions[nIdentity+nExpression,3]=zeros(nIdentity+nExpression,3)
    "MHR shape displacements at the corresponding skin vertex, in metres";
  input Real point[3]=zeros(3), normal[3]=zeros(3);
  input Real build=0, jaw=0, nose=0, hips=0 "Signed proportion controls, neutral at zero";
  input Real ease(unit="m")=0 "Additional outward garment allowance";
  input Integer outfit=1 "1 short sleeves, 2 long sleeves";
  output Real clothingDepth(unit="m") "Signed clothing margin at this rest vertex";
  input Boolean archBrows=false "Lift outer brow vertices";
  output Real stubble "Chin and lower cheek coverage";
  output Real fitted[3];
protected
  Real delta[3];
equation
  for axis in 1:3 loop
    delta[axis]=identity*directions[1:nIdentity,axis]+expression*directions[nIdentity+1:nIdentity+nExpression,axis];
  end for;
  stubble=max(0,min(1,(point[2]-1.45)/.045))*max(0,min(1,(1.59-point[2])/.035))*max(0,min(1,(point[3]-.026)/.045));
  fitted={0,if archBrows then .007*min(1,abs(point[1])/.05) else 0,0}+fitPoint(point,normal,delta,{build,jaw,nose,hips},ease);
  clothingDepth=clothingMargin(point,outfit);
end SurfaceSample;
