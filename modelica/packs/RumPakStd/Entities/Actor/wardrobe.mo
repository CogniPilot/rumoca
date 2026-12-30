within RumPakStd.Entities.Actor;
function wardrobe "Resolve seeded choices once for each appearance"
  input Appearance appearance;
  output Integer look[12] "Body, outfit, color, hair, build, jaw, nose, brows, beard, hair color, skin, eyes";
protected
  Integer state;
  Integer choices[12]={appearance.body,appearance.outfit,appearance.color,appearance.hair,
    appearance.build,appearance.jaw,appearance.nose,appearance.brows,appearance.beard,appearance.hairColor,appearance.skin,appearance.eyeColor};
  Integer counts[12]={2,2,5,7,3,3,3,3,2,6,3,4};
algorithm
  state := mod(appearance.seed,65536);
  for i in 1:12 loop
    state := integer(Rumoca.Rendering.StreetView.wardrobeState(state));
    look[i] := if choices[i] == 0 then 1+div(state*counts[i],65536)
      else max(1,min(counts[i],choices[i]));
  end for;
end wardrobe;
