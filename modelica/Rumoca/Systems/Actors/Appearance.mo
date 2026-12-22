within Rumoca.Systems.Actors;
record Appearance "Wardrobe for a walker or rider. Zero selects a variation from seed."
  Integer seed=1;
  Integer body(min=0,max=2)=0 annotation(choices(choice=1 "Masculine", choice=2 "Feminine"));
  Integer outfit(min=0,max=2)=0 annotation(choices(choice=1 "T-shirt and jeans", choice=2 "Crewneck and chinos"));
  Integer color(min=0,max=5)=0 annotation(choices(choice=1 "Teal", choice=2 "Ochre", choice=3 "Burgundy", choice=4 "Slate", choice=5 "Olive"));
  Integer hair(min=0,max=2)=0 annotation(choices(choice=1 "Styled", choice=2 "Shaved"));
end Appearance;
