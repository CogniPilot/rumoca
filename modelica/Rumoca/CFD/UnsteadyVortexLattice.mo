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

  function reversedFilament "True when filament a1 to b1 is filament a2 to b2 run backwards, bit for bit"
    input Real a1[3],b1[3],a2[3],b2[3];
    output Boolean reversed;
  algorithm
    reversed:=a1[1]==b2[1] and a1[2]==b2[2] and a1[3]==b2[3] and b1[1]==a2[1] and b1[2]==a2[2] and b1[3]==a2[3];
  end reversedFilament;

  function filamentVelocity "Velocity induced at a point by straight filaments of given circulation"
    input Real point[3],first[:,3],last[size(first,1),3],strength[size(first,1)];
    input Integer count;
    input Real core;
    output Real velocity[3];
  algorithm
    velocity:=zeros(3);
    for s in 1:count loop
      velocity:=velocity+strength[s]*VortexLattice.boundVelocity(point,first[s,:],last[s,:],core);
    end for;
  end filamentVelocity;

  function latticeFilaments "Each distinct filament of the bound and wake rings once, carrying its net circulation"
    input Real bound[:,4,3],circulation[size(bound,1)];
    input Integer nextChordPanel[size(bound,1)],trailingPanels[:];
    input Real wake[size(trailingPanels,1),:,4,3],wakeStrength[size(wake,1),size(wake,2)];
    input Integer wakeRows;
    output Real first[4*size(bound,1)+4*size(wake,1)*size(wake,2),3],last[size(first,1),3],strength[size(first,1)];
    output Integer count;
    output Integer upstream[size(bound,1)] "Panel whose rear filament is this panel's front one, else zero";
    output Integer above[size(bound,1)] "Panel whose root filament is this panel's tip one, else zero";
  protected
    Integer below[size(bound,1)],stripOf[size(bound,1)],stripAbove[size(wake,1)],stripBelow[size(wake,1)];
    Integer d,s,b,a,tip;
    Boolean merged;
    Real net;
  algorithm
    first:=zeros(size(first,1),3);
    last:=zeros(size(first,1),3);
    strength:=zeros(size(first,1));
    count:=0;
    upstream:=zeros(size(bound,1));
    above:=zeros(size(bound,1));
    below:=zeros(size(bound,1));
    stripOf:=zeros(size(bound,1));
    stripAbove:=zeros(size(wake,1));
    stripBelow:=zeros(size(wake,1));
    // Neighbours share a filament only where their end points are the same bits.
    for i in 1:size(bound,1) loop
      d:=nextChordPanel[i];
      if d>0 then
        if reversedFilament(bound[i,3,:],bound[i,2,:],bound[d,1,:],bound[d,4,:]) then
          upstream[d]:=i;
        end if;
      end if;
      for k in 1:size(bound,1) loop
        if above[i]==0 and below[k]==0 and k<>i then
          if reversedFilament(bound[i,4,:],bound[i,3,:],bound[k,2,:],bound[k,1,:]) then
            above[i]:=k;
            below[k]:=i;
          end if;
        end if;
      end for;
    end for;
    for strip in 1:size(wake,1) loop
      stripOf[trailingPanels[strip]]:=strip;
    end for;
    for strip in 1:size(wake,1) loop
      if below[trailingPanels[strip]]>0 then
        b:=stripOf[below[trailingPanels[strip]]];
        if b>0 then
          stripBelow[strip]:=b;
          stripAbove[b]:=strip;
        end if;
      end if;
    end for;

    for j in 1:size(bound,1) loop
      for edge in 1:4 loop
        tip:=if edge==1 then 4 else edge-1;
        merged:=false;
        net:=circulation[j];
        if edge==1 and upstream[j]>0 then
          net:=circulation[j]-circulation[upstream[j]];
        end if;
        if edge==2 and below[j]>0 then
          net:=circulation[j]-circulation[below[j]];
        end if;
        if edge==3 then
          d:=nextChordPanel[j];
          if d>0 then
            merged:=upstream[d]==j;
          else
            s:=stripOf[j];
            if s>0 and wakeRows>=1 then
              // The first wake row's front filament is the trailing edge run backwards.
              if reversedFilament(bound[j,3,:],bound[j,2,:],wake[s,1,1,:],wake[s,1,4,:]) then
                net:=circulation[j]-wakeStrength[s,1];
              end if;
            end if;
          end if;
        end if;
        if edge==4 then
          merged:=above[j]>0;
        end if;
        if not merged and abs(net)>0 then
          count:=count+1;
          first[count,:]:=bound[j,edge,:];
          last[count,:]:=bound[j,tip,:];
          strength[count]:=net;
        end if;
      end for;
    end for;

    for strip in 1:size(wake,1) loop
      for row in 1:min(wakeRows,size(wake,2)) loop
        for edge in 1:4 loop
          tip:=if edge==1 then 4 else edge-1;
          merged:=false;
          net:=wakeStrength[strip,row];
          if edge==1 then
            if row==1 then
              s:=trailingPanels[strip];
              merged:=nextChordPanel[s]==0 and stripOf[s]==strip and reversedFilament(bound[s,3,:],bound[s,2,:],wake[strip,1,1,:],wake[strip,1,4,:]);
            else
              if reversedFilament(wake[strip,row-1,3,:],wake[strip,row-1,2,:],wake[strip,row,1,:],wake[strip,row,4,:]) then
                net:=wakeStrength[strip,row]-wakeStrength[strip,row-1];
              end if;
            end if;
          end if;
          if edge==3 and row<min(wakeRows,size(wake,2)) then
            merged:=reversedFilament(wake[strip,row,3,:],wake[strip,row,2,:],wake[strip,row+1,1,:],wake[strip,row+1,4,:]);
          end if;
          if edge==2 then
            b:=stripBelow[strip];
            if b>0 then
              if reversedFilament(wake[strip,row,2,:],wake[strip,row,1,:],wake[b,row,4,:],wake[b,row,3,:]) then
                net:=wakeStrength[strip,row]-wakeStrength[b,row];
              end if;
            end if;
          end if;
          if edge==4 then
            a:=stripAbove[strip];
            if a>0 then
              merged:=reversedFilament(wake[a,row,2,:],wake[a,row,1,:],wake[strip,row,4,:],wake[strip,row,3,:]);
            end if;
          end if;
          if not merged and abs(net)>0 then
            count:=count+1;
            first[count,:]:=wake[strip,row,edge,:];
            last[count,:]:=wake[strip,row,tip,:];
            strength[count]:=net;
          end if;
        end for;
      end for;
    end for;
  end latticeFilaments;

  function advance "Convect prior rings, enforce no penetration, and shed new circulation at the trailing edges"
    input Real corners[:,4,3] "Panel root-leading, root-trailing, tip-trailing, tip-leading in inertial axes";
    input Integer nextChordPanel[size(corners,1)] "Downstream panel of each strip, zero on the trailing edge";
    input Integer trailingPanels[:] "One trailing-edge panel index for each wake strip";
    input Real air[size(corners,1),3] "Air velocity relative to each moving collocation point";
    input Real convection[3] "Prescribed inertial-frame advection of the wake nodes, m/s";
    input Real previousCirculation[size(corners,1)];
    input Real previousWake[size(trailingPanels,1),:,4,3] "Ordered by strip and wake age, youngest first";
    input Real previousWakeStrength[size(previousWake,1),size(previousWake,2)];
    input Integer previousRows(min=0) "Stored age rows of previousWake";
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
    Real first[4*size(corners,1)+4*size(previousWake,1)*size(previousWake,2),3],last[size(first,1),3],strength[size(first,1)];
    Integer filaments,upstream[size(corners,1)],above[size(corners,1)],owner[size(corners,1),4],ownerEdge[size(corners,1),4];
    Boolean need[size(corners,1),4];
    Real edgeInduced[size(corners,1),4,3];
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
      // A value choice rather than a branch per age row, so each row is written in place.
      // The youngest row is the new ring unless a negative previousRows left no row stored.
      for age in 1:min(1,size(previousWake,2)) loop
        wake[strip,age,:,:]:=if wakeRows>=1 then newWake else previousWake[strip,age,:,:];
      end for;
      for age in 2:size(previousWake,2) loop
        for vertex in 1:4 loop
          wake[strip,age,vertex,:]:=if age<=wakeRows then previousWake[strip,age-1,vertex,:]+wakeOffset else previousWake[strip,age,vertex,:];
        end for;
        wakeStrength[strip,age]:=if age<=wakeRows then previousWakeStrength[strip,age-1] else previousWakeStrength[strip,age];
      end for;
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

    if wakeRows>0 then
      // Each filament once, with the net circulation of the rings that share it (Katz and Plotkin 2001, sec. 12.3).
      (first,last,strength,filaments,upstream,above):=latticeFilaments(bound,circulation,nextChordPanel,trailingPanels,wake,wakeStrength,wakeRows);
      // An edge shared with a neighbour has the neighbour's midpoint, bit for bit, so its induced velocity is evaluated once.
      need:=fill(false,size(corners,1),4);
      owner:=zeros(size(corners,1),4);
      ownerEdge:=zeros(size(corners,1),4);
      for i in 1:size(corners,1) loop
        if active[i] then
          for edge in 1:4 loop
            if edge<>3 or nextChordPanel[i]>0 then
              owner[i,edge]:=i;
              ownerEdge[i,edge]:=edge;
              if edge==3 then
                if upstream[nextChordPanel[i]]==i then
                  owner[i,edge]:=nextChordPanel[i];
                  ownerEdge[i,edge]:=1;
                end if;
              end if;
              if edge==4 and above[i]>0 then
                owner[i,edge]:=above[i];
                ownerEdge[i,edge]:=2;
              end if;
              need[owner[i,edge],ownerEdge[i,edge]]:=true;
            end if;
          end for;
        end if;
      end for;
      edgeInduced:=zeros(size(corners,1),4,3);
      for k in 1:size(corners,1) loop
        for edge in 1:4 loop
          if need[k,edge] then
            ringTip:=if edge==1 then 4 else edge-1;
            edgeInduced[k,edge,:]:=filamentVelocity(.5*(bound[k,edge,:]+bound[k,ringTip,:]),first,last,strength,filaments,core);
          end if;
        end for;
      end for;
      for i in 1:size(corners,1) loop
        if active[i] then
          unsteadyForce[i,:]:=density*(circulation[i]-previousCirculation[i])/dt*areaNormal[i,:];
          force[i,:]:=unsteadyForce[i,:];
          for edge in 1:4 loop
            // The attached wake cancels the rear filament on a trailing-edge panel.
            if edge<>3 or nextChordPanel[i]>0 then
              ringTip:=if edge==1 then 4 else edge-1;
              velocity:=air[i,:]+edgeInduced[owner[i,edge],ownerEdge[i,edge],:];
              force[i,:]:=force[i,:]+density*circulation[i]*cross(velocity,bound[i,ringTip,:]-bound[i,edge,:]);
              if edge==1 then
                effectiveAir[i,:]:=velocity;
              end if;
            end if;
          end for;
        end if;
      end for;
    end if;
  end advance;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.CFD.UnsteadyVortexLattice.advance\">advance</a> with a
positive step in seconds and a prescribed wake convection vector in m/s. Supply
previous wake rings by strip and age, youngest first. The wake has finite storage.
Check <code>wakeRows</code> before carrying state forward because zero can indicate a
rejected solve.</p>
</html>"));
end UnsteadyVortexLattice;
