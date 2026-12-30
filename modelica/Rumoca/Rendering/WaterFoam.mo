within Rumoca.Rendering;
model WaterFoam "Air entrained by breaking bows and turbulent stern washes"
  input Real large,medium,fine,aeration,pixel,sunUp,viewUp;
  output Real red,green,blue,opacity;
protected
  Real light,body,pattern,coverage,nearWeight,fleck,blend;
equation
  pattern=.77+1.4*large/(1+20*pixel*pixel)+
      2*medium/(1+340*pixel*pixel)+1.6*fine/(1+4100*pixel*pixel);
  fleck=min(1,max(0,pattern));
  blend=.17+.83*fleck*fleck*(3-2*fleck);
  coverage=max(0,aeration*(.6+.7*pattern));
  nearWeight=1/(1+.24*pixel*pixel);
  body=nearWeight*min(1,max(0,viewUp*14))*min(.91,blend*1.33*coverage);
  light=.05+.95*min(1,max(0,(sunUp+.115)/.35));
  red=light*(.71+.21*body);
  green=light*(.89+.09*body);
  blue=light;
  opacity=body;
end WaterFoam;
