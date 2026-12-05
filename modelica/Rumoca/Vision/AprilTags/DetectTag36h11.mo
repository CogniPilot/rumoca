within Rumoca.Vision.AprilTags;
function DetectTag36h11 "Find the largest recognized tag36h11 marker in a grayscale image"
  input Real gray[:] "Grayscale intensity in 0..255, in row-major order";
  input Integer width "Image width in pixels";
  input Integer darkThreshold=86 "Threshold for finding connected black borders";
  input Integer permittedIds[:] = fill(-1,0) "Optional IDs to accept";
  output Integer id "-1 when no marker was found";
  output Real corners[4,2] "Canonical black border corners in pixel coordinates";
protected
  Integer height;
  Boolean visited[size(gray,1)];
  Integer queue[size(gray,1)];
  constant Integer dx[4]={1,-1,0,0};
  constant Integer dy[4]={0,0,1,-1};
  Integer first, last, u, v, neighborX, neighborY, rawId, index, adjacent;
  Real centre[2], point[2], p[4,2], decoded[4,2], delta[2], diagonal[2];
  Real dist, farthest, side, smallest, largest, bestArea, area;
algorithm
  id := -1;
  corners := zeros(4,2);
  if width<1 then
    return;
  end if;
  height := div(size(gray,1),width);
  visited := fill(false,size(gray,1));
  queue := fill(0,size(gray,1));
  bestArea := 0;
  for row in 1:height loop
    for column in 1:width loop
      index := (row-1)*width+column;
      if not visited[index] and gray[index]<=darkThreshold then
        visited[index] := true;
        first := 1;
        last := 1;
        queue[1] := index;
        centre := zeros(2);
        while first<=last loop
          u := 1+mod(queue[first]-1,width);
          v := 1+div(queue[first]-1,width);
          centre := centre+{u,v};
          for neighbor in 1:4 loop
            neighborX := u+dx[neighbor];
            neighborY := v+dy[neighbor];
            if neighborX>=1 and neighborX<=width and neighborY>=1 and neighborY<=height then
              adjacent := (neighborY-1)*width+neighborX;
              if not visited[adjacent] and gray[adjacent]<=darkThreshold then
                visited[adjacent] := true;
                last := last+1;
                queue[last] := adjacent;
              end if;
            end if;
          end for;
          first := first+1;
        end while;
        if last>=20 and 2*last<width*height then
          centre := centre/last;
          p := zeros(4,2);
          // Use a diagonal and the two extremal points on opposite sides.
          // This orders corners independently of camera roll.
          for corner in 1:2 loop
            farthest := -1;
            for pixel in 1:last loop
              point := {1+mod(queue[pixel]-1,width),1+div(queue[pixel]-1,width)};
              delta := point-centre;
              dist := delta*delta;
              if dist>farthest then
                farthest := dist;
                p[2*corner-1,:] := point;
              end if;
            end for;
            centre := p[1,:];
          end for;
          smallest := 0;
          largest := 0;
          diagonal := p[3,:]-p[1,:];
          for pixel in 1:last loop
            point := {1+mod(queue[pixel]-1,width),1+div(queue[pixel]-1,width)};
            delta := point-p[1,:];
            side := diagonal[1]*delta[2]-diagonal[2]*delta[1];
            if side<smallest then
              smallest := side;
              p[2,:] := point;
            elseif side>largest then
              largest := side;
              p[4,:] := point;
            end if;
          end for;
          area := 0.5*(largest-smallest);
          if largest>12 and smallest< -12 and area>bestArea then
            (rawId,decoded) := DecodeTag36h11(gray,width,p,permittedIds);
            if rawId>=0 then
              id := rawId;
              corners := decoded;
              bestArea := area;
            end if;
          end if;
        end if;
      end if;
    end for;
  end for;
end DetectTag36h11;
