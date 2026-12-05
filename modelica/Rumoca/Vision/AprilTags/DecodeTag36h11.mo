within Rumoca.Vision.AprilTags;
function DecodeTag36h11 "Identify and orient a tag from its projected black border"
  input Real gray[:] "Grayscale intensity in 0..255, in row-major order";
  input Integer width "Image width in pixels";
  input Real border[4,2] "Any cyclic clockwise sequence of border corners in image axes";
  input Integer permittedIds[:] = fill(-1,0) "Optional IDs to accept, empty allows the whole family";
  output Integer id "-1 when the samples do not decode";
  output Real corners[4,2] "Canonical corners ordered top left, top right, bottom right, bottom left";
protected
  Real H[3,3], location[3], grid[10,10], value, blackMax, whiteMin;
  Boolean mapped, inFrame;
  Integer height, column, row, word, x, y, u, v, candidate, orientation, matched;
algorithm
  id := -1;
  orientation := 0;
  corners := zeros(4,2);
  height := div(size(gray,1),max(1,width));
  (H,mapped) := QuadrilateralMap(border);
  if mapped and width>0 and height>0 then
    inFrame := true;
    blackMax := 0;
    whiteMin := 255;
    grid := zeros(10,10);
    // The quiet zone sits half a cell outside the measured black contour.
    for i in 1:10 loop
      for j in 1:10 loop
        location := H*{(j-1.5)/8,(i-1.5)/8,1};
        column := integer(location[1]/max(location[3],1e-6)+0.5);
        row := integer(location[2]/max(location[3],1e-6)+0.5);
        if location[3]>1e-6 and column>=1 and column<=width and row>=1 and row<=height then
          value := gray[(row-1)*width+column];
        else
          value := 0;
          inFrame := false;
        end if;
        grid[i,j] := value;
        if i==1 or i==10 or j==1 or j==10 then
          whiteMin := min(whiteMin,value);
        elseif i==2 or i==9 or j==2 or j==9 then
          blackMax := max(blackMax,value);
        end if;
      end for;
    end for;
    if inFrame and whiteMin-blackMax>=32 then
      for turn in 0:3 loop
        word := 0;
        for cell in 1:36 loop
          x := Tag36h11.x[cell];
          y := Tag36h11.y[cell];
          u := if turn==0 then x else if turn==1 then 7-y else if turn==2 then 7-x else y;
          v := if turn==0 then y else if turn==1 then x else if turn==2 then 7-y else 7-x;
          word := 2*word + (if 2*grid[v+2,u+2]>whiteMin+blackMax then 1 else 0);
        end for;
        matched := -1;
        if size(permittedIds,1)==0 then
          for code in 1:587 loop
            if word==Tag36h11.words[code] then
              matched := code-1;
            end if;
          end for;
        else
          for index in 1:size(permittedIds,1) loop
            candidate := permittedIds[index];
            if candidate>=0 and candidate<587 then
              if word==Tag36h11.words[candidate+1] then
                matched := candidate;
              end if;
            end if;
          end for;
        end if;
        if id<0 and matched>=0 then
          id := matched;
          orientation := turn;
        end if;
      end for;
    end if;
    if id>=0 then
      for corner in 1:4 loop
        corners[corner,:] := border[1+mod(corner+orientation-1,4),:];
      end for;
    end if;
  end if;
end DecodeTag36h11;
