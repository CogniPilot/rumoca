within RumPakStd.Entities.Pedestrian.Momentum;
function clothingMargin "Positive inside the clothed portion of the neutral body, in metres"
  input Real point[3];
  input Integer outfit;
  output Real margin;
protected
  Real side=abs(point[1]);
  Real height=point[2];
algorithm
  margin:=max(min(1.17-height,.25-side),
    max(min(1.395-height,.165-side),
    min(min(height-.96,1.418-height),(if outfit==2 then .49 else .238)-side)));
end clothingMargin;
