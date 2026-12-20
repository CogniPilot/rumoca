within Rumoca.Tests.Assertions;
function latticeFilamentGap "Shared-filament velocity of a ring lattice and its wake against the ring-by-ring sum"
  input Real nudge "Moved onto one ring's copy of an interior corner; any nonzero value must stop the two filaments there from merging";
  output Real gap "Largest velocity difference over the probe points, relative to the largest velocity";
  output Integer count "Filaments evaluated";
protected
  constant Integer bands=2, cells=3, rows=3;
  constant Real core=.025;
  constant Real probes[4,3]={{.3,.4,.5},{-1,2,.7},{2,-.5,1.3},{.9,.1,.6}};
  Real nodes[bands+1,cells+1,3], step[3]={.3,.02,0};
  Real bound[bands*cells,4,3], circulation[bands*cells];
  Integer next[bands*cells], trailing[bands];
  Real wake[bands,rows,4,3], strength[bands,rows];
  Real first[4*bands*cells+4*bands*rows,3], last[size(first,1),3], net[size(first,1)];
  Integer upstream[bands*cells], above[bands*cells];
  Real direct[3], merged[3], largest;
  Integer j;
algorithm
  for r in 1:bands+1 loop
    for c in 1:cells+1 loop
      nodes[r,c,:]:={.4*c, .05*c*c+.02*r, .7*r};
    end for;
  end for;
  bound:=zeros(bands*cells,4,3);
  circulation:=zeros(bands*cells);
  next:=zeros(bands*cells);
  for r in 1:bands loop
    for c in 1:cells loop
      j:=cells*(r-1)+c;
      // Corner order of Sailboat.sailLatticeCells: lower luff, lower leech, upper leech, upper luff.
      bound[j,1,:]:=nodes[r,c,:];
      bound[j,2,:]:=nodes[r,c+1,:];
      bound[j,3,:]:=nodes[r+1,c+1,:];
      bound[j,4,:]:=nodes[r+1,c,:];
      // Unequal strengths, so every merged filament carries a nonzero net circulation.
      circulation[j]:=1+.3*sin(j);
      next[j]:=if c<cells then j+1 else 0;
    end for;
    trailing[r]:=cells*r;
  end for;
  // Ring 1's upper leech corner is shared by its rear and tip filaments.
  bound[1,3,3]:=bound[1,3,3]+nudge;
  wake:=zeros(bands,rows,4,3);
  strength:=zeros(bands,rows);
  for s in 1:bands loop
    for row in 1:rows loop
      wake[s,row,1,:]:=nodes[s,cells+1,:]+(row-1)*step;
      wake[s,row,2,:]:=nodes[s,cells+1,:]+row*step;
      wake[s,row,3,:]:=nodes[s+1,cells+1,:]+row*step;
      wake[s,row,4,:]:=nodes[s+1,cells+1,:]+(row-1)*step;
      strength[s,row]:=.8+.2*cos(s+row);
    end for;
  end for;
  (first,last,net,count,upstream,above):=CFD.UnsteadyVortexLattice.latticeFilaments(bound,circulation,next,trailing,wake,strength,rows);
  gap:=0;
  largest:=0;
  for p in 1:size(probes,1) loop
    direct:=CFD.UnsteadyVortexLattice.wakeVelocity(probes[p,:],wake,strength,core,1,rows);
    for k in 1:bands*cells loop
      direct:=direct+circulation[k]*CFD.UnsteadyVortexLattice.ringVelocity(probes[p,:],bound[k,:,:],core);
    end for;
    merged:=CFD.UnsteadyVortexLattice.filamentVelocity(probes[p,:],first,last,net,count,core);
    gap:=max(gap,max(abs(direct-merged)));
    largest:=max(largest,max(abs(direct)));
  end for;
  gap:=gap/largest;
end latticeFilamentGap;
