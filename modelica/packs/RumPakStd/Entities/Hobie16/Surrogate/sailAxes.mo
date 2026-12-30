within RumPakStd.Entities.Hobie16.Surrogate;
function sailAxes "Rotate about the two raked luffs"
  input Real trim[2];
  output Real axes[2,3,3];
protected
  Real rake,x,z,c,s;
algorithm
  for k in 1:2 loop
    rake:=rakes[k];
    x:=-sin(rake);
    z:=cos(rake);
    c:=cos(trim[k]);
    s:=sin(trim[k]);
    axes[k,:,:]:=[c+x*x*(1-c),-z*s,x*z*(1-c);z*s,c,-x*s;x*z*(1-c),x*s,c+z*z*(1-c)];
  end for;
end sailAxes;
