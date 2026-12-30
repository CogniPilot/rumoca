within RumPakStd.Entities.Hobie16.Surrogate;
function features "The two hulls and moving sail frames seen from the boat"
  input Real x[31] "East, north, heading, motion and rig state";
  input Real field[11] "ENU wind, drift and orbit, local height and three hull samples";
  input Real u[18] "Helm, deck, crew and weather commands";
  input Trained.Scaling scaling;
  output Real encoded[79];
protected
  Real z[28],c,s,awx,awy,speed,ox,oy,rx,ry,alpha,beta;
  Real normalMain,normalJib,span,limit,gap,side,lead,port,starboard,slip;
  Real raw[79];
algorithm
  z:=x[4:31];
  c:=cos(x[3]);
  s:=sin(x[3]);
  awx:=(c*(field[1]-field[3])+s*(field[2]-field[4])-z[1])/5;
  awy:=(c*(field[2]-field[4])-s*(field[1]-field[3])-z[2])/5;
  speed:=sqrt(awx^2+awy^2+.000004);
  ox:=c*field[5]+s*field[6];
  oy:=c*field[6]-s*field[5];
  rx:=z[1]-ox;
  ry:=z[2]-oy;
  alpha:=z[10];
  beta:=z[11];
  normalMain:=-sin(alpha)*awx+cos(alpha)*awy;
  normalJib:=-sin(beta)*awx+cos(beta)*awy;
  span:=sqrt((1.78-1.96*cos(alpha))^2+(z[16]+1.96*sin(alpha))^2+(.365+1.96*z[15])^2);
  limit:=.285+1.96*(z[27]-.012)/.44;
  gap:=span-z[19];
  side:=1.8*sin(beta);
  lead:=1.74-1.8*cos(beta);
  port:=sqrt(lead^2+(z[23]+side)^2+.16)-z[20];
  starboard:=sqrt(lead^2+(z[23]-side)^2+.16)-z[21];
  slip:=ry-2.42*z[3]+rx*z[26];
  raw:=cat(1,z[1:6],{z[7]-field[8]},z[8:28],{
    awx,awy,speed,awx/speed,awy/speed,ox,oy,
    field[7],(z[7]-field[9]-.24)*4,field[10]*3,field[11]*5,
    rx*z[26],abs(rx)*ry,abs(rx)*z[3],rx*abs(rx)/12,awx*speed,awy*speed,
    normalMain,normalJib,normalMain*abs(normalMain),normalJib*abs(normalJib),
    normalMain*(awx*cos(alpha)+awy*sin(alpha)),normalJib*(awx*cos(beta)+awy*sin(beta)),
    (span-limit)*3,gap*12,max(0,gap)*60,port*4,starboard*4,
    (alpha-z[14])*10,slip,slip*abs(slip),ry*abs(ry),abs(rx)*z[26]},
    u[1:11],{u[8]*u[12],u[8]*u[13],u[9]*u[14],u[15],u[11]*u[16],u[11]*u[17],u[18]});
  for i in 1:79 loop
    encoded[i]:=max(-5,min(5,(raw[i]-scaling.offset[i,1])/scaling.scale[i,1]));
  end for;
end features;
