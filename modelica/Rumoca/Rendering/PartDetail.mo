within Rumoca.Rendering;
model PartDetail "Dimensions and self-illumination of a mesh in a distant view"
  input Real radius, scale, red, green, blue, intensity;
  output Real diameter, lit;
equation
  diameter = 2*radius*scale;
  lit = noEvent(if max(red,max(green,blue))*intensity >= 1 then 1 else 0);
end PartDetail;
