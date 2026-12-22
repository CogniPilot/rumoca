within Rumoca.Systems.Actors;
function wardrobe "Resolve seeded choices once for each appearance"
  input Appearance appearance;
  output Integer look[4] "Body, outfit, color, hair";
protected
  Integer state;
  Integer choices[4]={appearance.body,appearance.outfit,appearance.color,appearance.hair};
  Integer counts[4]={2,2,5,2};
algorithm
  state := mod(appearance.seed,65536);
  for i in 1:4 loop
    state := mod(25173*state+13849,65536);
    look[i] := if choices[i] == 0 then 1+div(state*counts[i],65536)
      else max(1,min(counts[i],choices[i]));
  end for;
end wardrobe;
