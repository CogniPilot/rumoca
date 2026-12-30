within Rumoca.Rendering;
model ImpactSample "Flash, smoke and spray inside a spreading impact volume"
  input Real distance, stretched, up, height, billow, curl, age, water, strength;
  output Real red, green, blue, extinction;
protected
  Real radius, boundary, floorFade, edge, density, cooling, heat, smoke, fire;
equation
  radius=stretched+0.22*(0.54-billow)+0.09*(0.5-curl);
  boundary=min(1,max(0,(radius-0.23)/0.20));
  floorFade=min(1,max(0,height/0.038));
  edge=min(1,max(0,(distance-0.41)/0.08));
  density=(1-boundary*boundary*(3-2*boundary))*(0.5+curl)*floorFade*floorFade*(3-2*floorFade)*(1-edge*edge*(3-2*edge));
  cooling=min(1,max(0,(radius+0.29*age+0.12*(0.5-curl)-0.08)/0.48));
  heat=1-cooling*cooling*(3-2*cooling);
  smoke=billow*(0.7+up);
  fire=heat*heat;
  red=water*(0.28+0.65*density)+(1-water)*((1-heat)*(0.014+0.146*smoke)+heat*(1.4+6.6*fire));
  green=water*(0.46+0.52*density)+(1-water)*((1-heat)*(0.012+0.128*smoke)+heat*(0.072+3.628*fire));
  blue=water*(0.55+0.45*density)+(1-water)*((1-heat)*(0.011+0.109*smoke)+heat*(0.005+0.715*fire));
  extinction=density*strength;
end ImpactSample;
