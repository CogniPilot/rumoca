within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
package AC33Air "Field evaluation shared by the AC33 slice and streamline samplers"
  import V=Rumoca.CFD.VortexLattice;
  function filaments
    input Real corners[40,4,3];
    output Real a[40,3],b[40,3],core[40];
  protected
    Real chord[3],span[3];
  algorithm
    for j in 1:40 loop
      a[j,:]:=.75*corners[j,1,:]+.25*corners[j,2,:];
      b[j,:]:=.75*corners[j,4,:]+.25*corners[j,3,:];
      chord:=.5*(corners[j,2,:]-corners[j,1,:]+corners[j,3,:]-corners[j,4,:]);
      span:=b[j,:]-a[j,:];
      core[j]:=max(.002,.04*min(sqrt(chord*chord),sqrt(span*span)));
    end for;
  end filaments;
  function velocity
    input Real p[3],a[40,3],b[40,3],core[40],gamma[40],jet,wire[8];
    output Real u[3];
  algorithm
    u:=jet*TwistWires.direction(p[3],wire);
    for j in 1:40 loop
      u:=u+gamma[j]*(V.boundVelocity(p,a[j,:],b[j,:],core[j])+
        V.wakeVelocity(p,a[j,:],b[j,:],{1,0,0},core[j]));
    end for;
  end velocity;
end AC33Air;
