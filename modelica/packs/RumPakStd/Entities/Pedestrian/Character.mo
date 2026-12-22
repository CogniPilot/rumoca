within RumPakStd.Entities.Pedestrian;
partial model Character "Shared character definition for walkers and vehicle occupants"
  parameter Real height(unit="m",min=.5)=1.72;
  input Appearance appearance;
  output Integer look[12]=wardrobe(appearance);
  output Real stature(unit="m")=if appearance.heightCm>0 then .01*appearance.heightCm else height;
  output Real proportions[4]={look[5]-2,look[6]-2,look[7]-2,if look[1]==2 then .65 else -.25};
  output Real garmentEase(unit="m")=appearance.ease;
  output Real shapeWeights[Momentum.nIdentity+Momentum.nExpression];
equation
  for i in 1:Momentum.nIdentity loop
    shapeWeights[i]=appearance.identity[i];
  end for;
  for i in 1:Momentum.nExpression loop
    shapeWeights[Momentum.nIdentity+i]=appearance.expression[i]+
      (if i==33 or i==34 then appearance.smile else 0);
  end for;
end Character;
