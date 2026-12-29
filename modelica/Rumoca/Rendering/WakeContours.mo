within Rumoca.Rendering;
model WakeContours "Signed contour lines on one cell of a sampled wake"
  input Real corners[4,3] "Grid positions in ENU, counterclockwise from the lower left";
  input Real tide;
  output Real lines[24,7] "Two ENU points and signed displacement in metres. Zero denotes an unused row";
protected
  function segments
    input Real points[4,3];
    input Real water;
    output Real geometry[24,7];
  protected
    constant Real levels[12]={-.4,-.2,-.1,-.05,-.02,-.005,.005,.02,.05,.1,.2,.4};
    Integer n,k,j;
    Real crossPoint[4,3],fraction,h,meanHeight;
    Boolean other;
  algorithm
    geometry:=zeros(24,7);
    crossPoint:=zeros(4,3);
    meanHeight:=.25*sum(points[:,3]);
    k:=0;
    for i in 1:12 loop
      h:=water+levels[i];
      n:=0;
      for edge in 1:4 loop
        j:=if edge==4 then 1 else edge+1;
        if (points[edge,3]>h)<>(points[j,3]>h) then
          n:=n+1;
          fraction:=(h-points[edge,3])/(points[j,3]-points[edge,3]);
          crossPoint[n,:]:=points[edge,:]+fraction*(points[j,:]-points[edge,:]);
        end if;
      end for;
      if n>=2 then
        // In a saddle the centre decides which opposite corners connect.
        other:=n==4 and (points[1,3]>h)<>(meanHeight>h);
        k:=k+1;
        geometry[k,:]:=cat(1,crossPoint[1,:],crossPoint[if other then 4 else 2,:],{levels[i]});
        if n==4 then
          k:=k+1;
          geometry[k,:]:=cat(1,crossPoint[3,:],crossPoint[if other then 2 else 4,:],{levels[i]});
        end if;
      end if;
    end for;
  end segments;
equation
  lines=segments(corners,tide);
end WakeContours;
