within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model AC33Slice "Sample a rotatable section and the magnitude of the regularized field curl"
  constant Integer cols=45,rows=31;
  input Real corners[40,4,3],gamma[40],wire[8],jet(start=7.284);
  input Real azimuth,elevation,offset;
  output Real points[rows,cols,3],velocitySample[rows,cols,3],speed[rows,cols],curl[rows,cols];
protected
  function sampleField
  input Real corners[40,4,3],gamma[40],wire[8],jet;
  input Real azimuth,elevation,offset;
  output Real points[31,45,3],velocitySample[31,45,3],speed[31,45],curl[31,45];
protected
  constant Integer rows=31,cols=45;
  Real a[40,3],b[40,3],core[40],axisU[3],axisV[3],normal[3],center[3],p[3],du[3],dv[3],dn[3],omega[3];
  Real grid[rows+2,cols+2,3];
  constant Real h=.09,rad=0.0174532925199433;
algorithm
  (a,b,core):=AC33Air.filaments(corners);
  normal:={cos(azimuth*rad)*cos(elevation*rad),sin(azimuth*rad)*cos(elevation*rad),sin(elevation*rad)};
  axisU:={-sin(azimuth*rad),cos(azimuth*rad),0};
  axisV:=cross(normal,axisU);
  center:={0,0,1.75}+offset*normal;
  for j in 1:rows+2 loop
    for i in 1:cols+2 loop
      p:=center+h*((i-(cols+3)/2)*axisU+(j-(rows+3)/2)*axisV);
      grid[j,i,:]:=AC33Air.velocity(p,a,b,core,gamma,jet,wire);
    end for;
  end for;
  for j in 1:rows loop
    for i in 1:cols loop
      p:=center+h*((i-(cols+1)/2)*axisU+(j-(rows+1)/2)*axisV);
      points[j,i,:]:=p;
      velocitySample[j,i,:]:=grid[j+1,i+1,:];
      speed[j,i]:=sqrt(velocitySample[j,i,:]*velocitySample[j,i,:]);
      du:=(grid[j+1,i+2,:]-grid[j+1,i,:])/(2*h);
      dv:=(grid[j+2,i+1,:]-grid[j,i+1,:])/(2*h);
      dn:=(AC33Air.velocity(p+h*normal,a,b,core,gamma,jet,wire)-
        AC33Air.velocity(p-h*normal,a,b,core,gamma,jet,wire))/(2*h);
      omega:=cross(axisU,du)+cross(axisV,dv)+cross(normal,dn);
      curl[j,i]:=sqrt(omega*omega);
    end for;
  end for;
  end sampleField;
equation
  (points,velocitySample,speed,curl)=sampleField(corners,gamma,wire,jet,azimuth,elevation,offset);
end AC33Slice;
