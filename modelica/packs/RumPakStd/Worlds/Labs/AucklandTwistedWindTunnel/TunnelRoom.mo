within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel;
model TunnelRoom "Coarse transient artificial-compressibility finite volumes, from the fan inlets into the room"
  constant Integer nx=36,ny=14,nz=8,n=nx*ny*nz;
  output Real x[37]={-25,-23,-22.1,-21.8,-21.3,-20.7,-19.6,-18.5,-17.5,-17.1,-16.7,-15,-12,-9,-6,-5,-4.5,-4.2,-3.5,-2.5,-1.6,-1.2,-.9,-.6,-.3,0,.3,.6,.9,1.2,1.6,2.25,3.5,5,7,10,14};
  output Real y[15]={-8,-5,-3.5,-2.6,-1.8,-1,-.5,0,.5,1,1.8,2.6,3.5,5,8};
  output Real z[9]={0,.5,.9,1.4,1.9,2.5,3,3.5,6};
  input Real prior[n,4] "Velocity and kinematic pressure";
  input Real fanRpm,wire[8],dt;
  output Real field[n,4];
protected
  function stepVolume
    input Real x[37],y[15],z[9],prior[4032,4],fanRpm,wire[8],dt;
    output Real result[4032,4];
  protected
    constant Integer nx=36,ny=14,nz=8;
    constant Real ac=24 "Artificial pressure wave speed, m/s";
    Real c[3],h[3],face,change[4],left[4],right[4],flux[4],s,u[3],r,head,jet,turn,rate;
    Integer ijk[3],stride[3],cell,next,side;
    Boolean boundary,wall,duct;
  algorithm
    stride:={1,nx,nx*ny};
    result:=prior;
    for k in 1:nz loop
      for j in 1:ny loop
        for i in 1:nx loop
          ijk:={i,j,k};
          cell:=i+nx*(j-1+ny*(k-1));
          c:={.5*(x[i]+x[i+1]),.5*(y[j]+y[j+1]),.5*(z[k]+z[k+1])};
          h:={x[i+1]-x[i],y[j+1]-y[j],z[k+1]-z[k]};
          duct:=c[1]>=-22.1 and c[1]< -3.5;
          change:=zeros(4);
          for axis in 1:3 loop
            for faceIndex in 1:2 loop
              side:=2*faceIndex-3;
              face:=c[axis]+side*h[axis]/2;
              boundary:=if side<0 then ijk[axis]==1 else ijk[axis]==(if axis==1 then nx elseif axis==2 then ny else nz);
              wall:=(axis==3 and (abs(face)<1e-6 or (abs(face-3.5)<1e-6 and c[1]>=-22.1 and c[1]<2.25 and abs(c[2])<3.5))) or
                (axis==2 and duct and abs(abs(face)-3.5)<1e-6 and c[3]<3.5);
              left:=prior[cell,:];
              if wall then
                right:=left;
                right[axis]:=-left[axis];
              elseif boundary then
                right:=left;
                // Open room boundary at ambient pressure; incoming ambient air starts at rest.
                right[4]:=0;
                if side*left[axis]<0 then right[1:3]:=zeros(3); end if;
              else
                next:=cell+side*stride[axis];
                right:=prior[next,:];
              end if;
              s:=.5*(left[axis]+right[axis]);
              // Acoustic upwind pressure and normal velocity at the face.
              head:=.5*(left[4]+right[4])-.5*ac*side*(right[axis]-left[axis]);
              s:=s-.5*side*(right[4]-left[4])/ac;
              flux[1:3]:=side*Rumoca.CFD.FiniteVolume.upwindFlux(side*s,left[1:3],right[1:3]);
              flux[axis]:=flux[axis]+head;
              flux[4]:=ac*ac*s;
              change:=change-side*flux/h[axis];
            end for;
          end for;
          u:=prior[cell,1:3];
          r:=sqrt((abs(c[2])-1.72)^2+(c[3]-1.53)^2);
          if c[1]>=-21.8 and c[1]< -21.3 and r>.3 and r<1.5 then
            jet:=max(0,fanRpm)/720*8;
            // Actuator disk pressure head falls with local through-flow.
            change[1]:=change[1]+(2.3*jet^2-.35*u[1]*abs(u[1]))/h[1];
            change[2]:=change[2]-.18*jet*(c[3]-1.53)/1.5;
            change[3]:=change[3]+.18*jet*(c[2]-(if c[2]>0 then 1.72 else -1.72))/1.5;
          end if;
          if abs(c[2])<3.5 and c[3]<3.5 then
            if c[1]>=-18.5 and c[1]< -17.5 then
              change[2:3]:=change[2:3]-3*abs(u[1])*u[2:3];
              change[1]:=change[1]-.07*u[1]*abs(u[1]);
            elseif c[1]>=-17.5 and c[1]< -16.7 then
              change[1]:=change[1]-.12*u[1]*abs(u[1]) / h[1];
            elseif c[1]>=-5 and c[1]< -4.5 then
              change[1]:=change[1]-.07*u[1]*abs(u[1])/h[1];
            elseif c[1]>=-4.2 and c[1]< -3.5 and max(abs(wire))>0 then
              turn:=atan(2*TwistWires.displacement(c[3],wire)/TwistWires.chord);
              rate:=abs(u[1])/h[1];
              change[2]:=change[2]+rate*(u[1]*tan(turn)-u[2]);
            end if;
          end if;
          result[cell,:]:=prior[cell,:]+dt*change;
        end for;
      end for;
    end for;
  end stepVolume;
equation
  field=stepVolume(x,y,z,prior,fanRpm,wire,dt);
end TunnelRoom;
