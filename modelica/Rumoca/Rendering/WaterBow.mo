within Rumoca.Rendering;
model WaterBow "Local pressure ridge and aerated sheet at a wetted stem"
  input Real aft,across,slip,halfWidth,head,breaking,pixel;
  output Real height,forwardSlope,leftSlope,foam;
protected
  Real run,beam,reach,spread,width,soft,offset,gate,entry,taper,sheet,wet;
  Real side,flank,crest,slope,froth;
equation
  run=max(0,aft);
  beam=across+slip*run;
  reach=min(.26,2.6*halfWidth);
  spread=reach*run/(.53+run);
  width=.105+.065*run;
  soft=sqrt(width*width+pixel*pixel);
  offset=abs(beam)-halfWidth-spread;
  entry=min(1,max(0,(aft+.13)/.42));
  taper=min(1,max(0,(run-.48)/1.24));
  gate=entry*entry*(3-2*entry);
  sheet=gate*(1-taper*taper*(3-2*taper));
  wet=min(1,head*85);
  side=beam/sqrt(beam*beam+.0004);
  flank=1/(.53+run);
  crest=exp(-1.9*offset*offset/(soft*soft))*width/soft;
  height=sheet*head*crest;
  slope=-3.8*offset*height/(soft*soft);
  forwardSlope=slope*(reach*.53*flank*flank-side*slip);
  leftSlope=slope*side;
  froth=exp(-.85*offset*offset/(soft*soft))*width/soft;
  foam=wet*sheet*(.44+1.14*breaking)*froth;
end WaterBow;
