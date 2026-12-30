within RumPakStd.Entities.Actor.Momentum;
function clothingMargin "Positive inside the clothed portion of the neutral body, in metres"
  input Real point[3];
  input Integer outfit;
  output Real margin;
algorithm
  margin:=Rumoca.Rendering.StreetView.garmentMargin(point[1],point[2],outfit);
end clothingMargin;
