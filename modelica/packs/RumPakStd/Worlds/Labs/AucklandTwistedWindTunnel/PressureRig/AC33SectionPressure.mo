within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model AC33SectionPressure "Bernoulli pressure recovery from the discrete vortex sheet"
  input Real corners[40,4,3],effective[40,3],gamma[40],jet(start=7.284);
  output Real lee[40],windward[40];
protected
  function surfaceCp
    input Real points[4,3],u[3],circulation,referenceSpeed;
    output Real cpLee,cpWindward;
  protected
    Real chord[3],span[3],width[3],jump[3],uLee[3],uWind[3];
  algorithm
    chord:=.5*(points[2,:]-points[1,:]+points[3,:]-points[4,:]);
    span:=.75*(points[4,:]-points[1,:])+.25*(points[3,:]-points[2,:]);
    width:=chord-span*((chord*span)/max(1e-14,span*span));
    jump:=circulation*width/max(1e-14,width*width);
    // On starboard tack the leeward face is on the port side of the rig.
    uLee:=u+.5*jump;
    uWind:=u-.5*jump;
    cpLee:=1-uLee*uLee/max(1e-12,referenceSpeed^2);
    cpWindward:=1-uWind*uWind/max(1e-12,referenceSpeed^2);
  end surfaceCp;
equation
  for i in 1:40 loop
    (lee[i],windward[i])=surfaceCp(corners[i,:,:],effective[i,:],gamma[i],jet);
  end for;
end AC33SectionPressure;
