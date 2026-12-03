within Rumoca.CFD;
package UnsteadyVortexLattice "Ring lattice with a finite, prescribed-convection wake"
  function ringVelocity
    input Real point[3],ring[4,3],core;
    output Real velocity[3];
  protected
    Integer tip;
  algorithm
    velocity:=zeros(3);
    for root in 1:4 loop
      tip:=if root==1 then 4 else root-1;
      velocity:=velocity+VortexLattice.boundVelocity(point,ring[root,:],ring[tip,:],core);
    end for;
  end ringVelocity;

  function wakeVelocity
    input Real point[3],wakeCorners[:,:,4,3],strength[size(wakeCorners,1),size(wakeCorners,2)],core;
    input Integer firstRow,ageRows;
    output Real velocity[3];
  protected
    Real priorStrength,rowStrength,spanStrength;
  algorithm
    velocity:=zeros(3);
    for strip in 1:size(wakeCorners,1) loop
      priorStrength:=0;
      for row in 1:size(wakeCorners,2) loop
        if row>=firstRow and row<=ageRows then
          rowStrength:=strength[strip,row];
          // Adjacent age rows share a spanwise filament with opposite signs.
          spanStrength:=rowStrength-priorStrength;
          if abs(spanStrength)>0 then
            velocity:=velocity+spanStrength*VortexLattice.boundVelocity(point,wakeCorners[strip,row,1,:],wakeCorners[strip,row,4,:],core);
          end if;
          if abs(rowStrength)>0 then
            velocity:=velocity+rowStrength*(
              VortexLattice.boundVelocity(point,wakeCorners[strip,row,4,:],wakeCorners[strip,row,3,:],core)+
              VortexLattice.boundVelocity(point,wakeCorners[strip,row,2,:],wakeCorners[strip,row,1,:],core));
            if row==ageRows then
              velocity:=velocity+rowStrength*VortexLattice.boundVelocity(point,wakeCorners[strip,row,3,:],wakeCorners[strip,row,2,:],core);
            end if;
          end if;
          priorStrength:=rowStrength;
        end if;
      end for;
    end for;
  end wakeVelocity;

  function advance "Convect prior rings, enforce no penetration, and shed new circulation at the trailing edges"
    input Real corners[:,4,3] "Panel root-leading, root-trailing, tip-trailing, tip-leading in inertial axes";
    input Integer nextChordPanel[size(corners,1)] "Downstream panel of each strip, zero on the trailing edge";
    input Integer trailingPanels[:] "One trailing-edge panel index for each wake strip";
    input Real air[size(corners,1),3] "Air velocity relative to each moving collocation point";
    input Real convection[3] "Prescribed inertial-frame advection of the wake nodes, m/s";
    input Real previousCirculation[size(corners,1)];
    input Real previousWake[size(trailingPanels,1),:,4,3] "Ordered by strip and wake age, youngest first";
    input Real previousWakeStrength[size(previousWake,1),size(previousWake,2)];
    input Integer previousRows;
    input Real dt "Positive time since the preceding step, s";
    input Real vortexCore=.004 "Uniform desingularization radius, m";
    input Boolean activePanels[size(corners,1)]=fill(true,size(corners,1)) "Panels eligible for attached flow";
    input Real density(unit="kg/m3")=VortexLattice.airDensity;
    output Real force[size(corners,1),3],unsteadyForce[size(corners,1),3];
    output Real effectiveAir[size(corners,1),3],circulation[size(corners,1)];
    output Real wake[size(previousWake,1),size(previousWake,2),4,3];
    output Real wakeStrength[size(previousWake,1),size(previousWake,2)];
    output Integer wakeRows "Stored wake age rows, zero also indicates a rejected solve";
  protected
    Real bound[size(corners,1),4,3],collocation[size(corners,1),3],areaNormal[size(corners,1),3];
    Real matrix[size(corners,1),size(corners,1)],rhs[size(corners,1)],influence[size(corners,1)];
    Real wakeOffset[3],newWake[4,3],center[3],normal[3],induced[3],velocity[3],diagonal,core;
    Real chord[3],longestCell,referenceSpeed,observedCirculation;
    Boolean active[size(corners,1)];
    Integer ringTip,downstream,source;
  algorithm
    force:=zeros(size(corners,1),3);
    unsteadyForce:=force;
    effectiveAir:=air;
    circulation:=previousCirculation;
    wake:=previousWake;
    wakeStrength:=previousWakeStrength;
    wakeRows:=previousRows;
    if dt<=0 then
      return;
    end if;

    core:=max(.0001,vortexCore);
    wakeOffset:=dt*convection;
    wakeRows:=min(size(previousWake,2),previousRows+1);
    longestCell:=.001;
    referenceSpeed:=sqrt(convection*convection);
    for j in 1:size(corners,1) loop
      bound[j,1,:]:=.75*corners[j,1,:]+.25*corners[j,2,:];
      bound[j,4,:]:=.75*corners[j,4,:]+.25*corners[j,3,:];
      downstream:=nextChordPanel[j];
      if downstream>0 then
        bound[j,2,:]:=.75*corners[downstream,1,:]+.25*corners[downstream,2,:];
        bound[j,3,:]:=.75*corners[downstream,4,:]+.25*corners[downstream,3,:];
      else
        bound[j,2,:]:=corners[j,2,:];
        bound[j,3,:]:=corners[j,3,:];
      end if;
      collocation[j,:]:=.125*(corners[j,1,:]+corners[j,4,:])+.375*(corners[j,2,:]+corners[j,3,:]);
      areaNormal[j,:]:=.5*cross(corners[j,3,:]-corners[j,1,:],corners[j,4,:]-corners[j,2,:]);
      active[j]:=activePanels[j] and areaNormal[j,:]*areaNormal[j,:]>1e-20;
      if active[j] then
        chord:=.5*(corners[j,2,:]-corners[j,1,:]+corners[j,3,:]-corners[j,4,:]);
        longestCell:=max(longestCell,sqrt(chord*chord));
        referenceSpeed:=max(referenceSpeed,sqrt(air[j,:]*air[j,:]));
      end if;
    end for;
    for strip in 1:size(trailingPanels,1) loop
      source:=trailingPanels[strip];
      newWake[1,:]:=corners[source,2,:];
      newWake[4,:]:=corners[source,3,:];
      newWake[2,:]:=(if previousRows>0 then previousWake[strip,1,1,:] else corners[source,2,:])+wakeOffset;
      newWake[3,:]:=(if previousRows>0 then previousWake[strip,1,4,:] else corners[source,3,:])+wakeOffset;
      wake[strip,:,:,:]:={if age==1 then newWake[vertex,axis]
        elseif age<=wakeRows then previousWake[strip,age-1,vertex,axis]+wakeOffset[axis]
        else previousWake[strip,age,vertex,axis]
        for axis in 1:3,vertex in 1:4,age in 1:size(previousWake,2)};
      wakeStrength[strip,:]:={if age>1 and age<=wakeRows then previousWakeStrength[strip,age-1]
        else previousWakeStrength[strip,age] for age in 1:size(previousWake,2)};
    end for;

    matrix:=zeros(size(corners,1),size(corners,1));
    rhs:=zeros(size(corners,1));
    for i in 1:size(corners,1) loop
      influence:=zeros(size(corners,1));
      normal:=areaNormal[i,:]/max(1e-10,sqrt(areaNormal[i,:]*areaNormal[i,:]));
      if active[i] then
        for j in 1:size(corners,1) loop
          if active[j] then
            influence[j]:=normal*ringVelocity(collocation[i,:],bound[j,:,:],core);
          end if;
        end for;
        // Match each new wake ring to its bound trailing-edge ring before solving.
        for strip in 1:size(trailingPanels,1) loop
          source:=trailingPanels[strip];
          if active[source] then
            influence[source]:=influence[source]+normal*ringVelocity(collocation[i,:],wake[strip,1,:,:],core);
          end if;
        end for;
      end if;
      diagonal:=influence[i];
      if abs(diagonal)>1e-6 then
        matrix[i,:]:=influence/diagonal;
        induced:=wakeVelocity(collocation[i,:],wake,wakeStrength,core,2,wakeRows);
        rhs[i]:=-((air[i,:]+induced)*normal)/diagonal;
      else
        matrix[i,i]:=1;
      end if;
    end for;
    circulation:=VortexLattice.solveCirculation(matrix,rhs);
    // A bound ring stores the potential jump integrated from the leading edge.
    // Circulation far above the velocity–chord scale is an invalid wake state.
    observedCirculation:=0;
    for i in 1:size(corners,1) loop
      observedCirculation:=max(observedCirculation,abs(circulation[i]));
    end for;
    if observedCirculation>6*longestCell*max(.01,referenceSpeed) then
      circulation:=zeros(size(corners,1));
      wakeRows:=0;
    end if;
    for strip in 1:size(trailingPanels,1) loop
      wakeStrength[strip,1]:=circulation[trailingPanels[strip]];
    end for;

    for i in 1:size(corners,1) loop
      if active[i] and wakeRows>0 then
        unsteadyForce[i,:]:=density*(circulation[i]-previousCirculation[i])/dt*areaNormal[i,:];
        force[i,:]:=unsteadyForce[i,:];
        for edge in 1:4 loop
          // The attached wake cancels the rear filament on a trailing-edge panel.
          if edge<>3 or nextChordPanel[i]>0 then
            ringTip:=if edge==1 then 4 else edge-1;
            center:=.5*(bound[i,edge,:]+bound[i,ringTip,:]);
            velocity:=air[i,:]+wakeVelocity(center,wake,wakeStrength,core,1,wakeRows);
            for j in 1:size(corners,1) loop
              if abs(circulation[j])>0 then
                velocity:=velocity+circulation[j]*ringVelocity(center,bound[j,:,:],core);
              end if;
            end for;
            force[i,:]:=force[i,:]+density*circulation[i]*cross(velocity,bound[i,ringTip,:]-bound[i,edge,:]);
            if edge==1 then
              effectiveAir[i,:]:=velocity;
            end if;
          end if;
        end for;
      end if;
    end for;
  end advance;
end UnsteadyVortexLattice;
