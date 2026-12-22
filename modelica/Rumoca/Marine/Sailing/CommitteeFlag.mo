within Rumoca.Marine.Sailing;
model CommitteeFlag "Mast-mounted cloth in east, north and up axes relative to the hoist"
  extends Rumoca.Simulation.Robotics.MountedEntity;
  input Real wind[2],deck[12];
  constant Integer cols=9,rows=7,n=cols*rows;
  constant Real step=.01;
  discrete Real state[n,6](each start=0,each fixed=true);
  output Real vertex[n,3]=state[:,1:3];
  function advanceCommitteeFlag
    input Real prior[n,6],mast[3],base[3],air[2],t;
    output Real nextState[n,6];
  protected
    constant Real dx=.98/(cols-1),dy=.72/(rows-1),dt=step/2;
    constant Integer link[6]={1,cols,cols+1,cols-1,2,2*cols};
    constant Real rest[6]={dx,dy,sqrt(dx^2+dy^2),sqrt(dx^2+dy^2),2*dx,2*dy};
    constant Real stiffness[6]={1,1,.18,.18,.05,.05};
    Real p[n,3],v[n,3],before[n,3],axis[3],side[3],d[3],relative[3],normal[3],gust[3],vn,eddy,speed,wi,wj;
    Integer i,j;
  algorithm
    p:=prior[:,1:3];
    v:=prior[:,4:6];
    // Seed a small fold so gravity can buckle a perfectly still sheet.
    if p[1,:]*p[1,:]<.01 then
      axis:={air[1],air[2],0}-base;
      if axis*axis<.01 then axis:={1,0,0}; end if;
      axis:=axis-mast*(axis*mast);
      axis:=axis/max(.001,sqrt(axis*axis));
      side:=cross(mast,axis);
      for r in 1:rows loop
        for c in 1:cols loop
          i:=(r-1)*cols+c;
          p[i,:]:=(.36-(r-1)*dy)*mast+(c-1)*dx*(axis+.018*sin(i*1.7)*side);
          v[i,:]:=base;
        end for;
      end for;
    end if;
    // Perturb the incident flow, leaving cloth displacement to the solver.
    eddy:=.09*sin(13*t)+.06*sin(21.3*t+1)+.04*sin(34.6*t);
    gust:={air[1]-eddy*air[2],air[2]+eddy*air[1],0};
    for substep in 1:2 loop
      before:=p;
      for r in 1:rows loop
        i:=(r-1)*cols+1;
        p[i,:]:=(.36-(r-1)*dy)*mast;
        for c in 2:cols loop
          i:=(r-1)*cols+c;
          normal:=cross(before[min(i+1,r*cols),:]-before[i-1,:],
            before[max(c,i-cols),:]-before[min(n-cols+c,i+cols),:]);
          normal:=normal/max(1e-8,sqrt(normal*normal));
          relative:=gust-v[i,:];
          speed:=sqrt(relative*relative);
          relative:=relative*(30/max(30,speed));
          vn:=relative*normal;
          // Pressure and skin friction on 120 g/m² cloth.
          v[i,:]:=v[i,:]+dt*(.5*1.225/.12*(1.2*vn*abs(vn)*normal+.04*min(30,speed)*relative)-{0,0,9.81});
          p[i,:]:=before[i,:]+dt*(v[i,:]-base);
        end for;
      end for;
      for sweep in 1:5 loop
        for r in 1:rows loop
          for c in 1:cols loop
            i:=(r-1)*cols+c;
            for k in 1:6 loop
              if (k==1 and c>1) or (k==2 and r>1 and c>1) or (k==3 and r>1 and c>1)
                or (k==4 and r>1 and c<cols) or (k==5 and c>2) or (k==6 and r>2 and c>1) then
                j:=i-link[k];
                wi:=if c==1 then 0 else 1;
                wj:=if mod(j-1,cols)==0 then 0 else 1;
                d:=p[j,:]-p[i,:];
                d:=stiffness[k]*(1-rest[k]/max(1e-6,sqrt(d*d)))/(wi+wj)*d;
                p[i,:]:=p[i,:]+wi*d;
                p[j,:]:=p[j,:]-wj*d;
              end if;
            end for;
          end for;
        end for;
      end for;
      for m in 1:n loop
        v[m,:]:=base+(.993/dt)*(p[m,:]-before[m,:]);
      end for;
    end for;
    nextState:=cat(2,p,v);
  end advanceCommitteeFlag;
protected
  Real rotation[3,3],mastVelocity[3];
equation
  rendered.nLinks=0;
  rotation=Rumoca.LieGroups.SO3.EulerB321.to_DCM({deck[4],-deck[6],deck[5]});
  mastVelocity=deck[7:9]+cross(deck[10:12],rotation*offset);
  when sample(0,.01) then
    state=advanceCommitteeFlag(pre(state),rotation[:,3],mastVelocity,wind,time);
  end when;
end CommitteeFlag;
