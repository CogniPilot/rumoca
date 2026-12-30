within RumPakCities.Worlds.Survey;
model World "Surveyed streets in a local east, north and up frame"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=3, redeclare function air = shelteredAir,
    site=TerrainData.site,
    collision(final hasTerrainSurface=true,final terrainUsesData=false),
    redeclare function terrainSurface = contactPatch,
    redeclare function terrain = ground,
    redeclare function surface = freeSurface);

  function room "Signed distance inside the nearest occupied footprint and its floor"
    input Real position[3];
    output Real inside;
    output Real floorLevel;
    output Real ceiling;
  protected
    Real houses[TerrainData.count,8]=TerrainData.homes;
    Real dx,dy,x,y,clearance;
  algorithm
    inside := -1e6;
    floorLevel := 0;
    ceiling := 0;
    for i in 1:TerrainData.count loop
      dx := position[1]-houses[i,1];
      dy := position[2]-houses[i,2];
      if abs(dx)+abs(dy)<54 then
        x := dx*houses[i,4]+dy*houses[i,5];
        y := dy*houses[i,4]-dx*houses[i,5];
        clearance := min(min(x,houses[i,6]-x),min(y,houses[i,7]-y));
        if clearance>inside then
          inside := clearance;
          floorLevel := houses[i,3];
          ceiling := floorLevel+houses[i,8];
        end if;
      end if;
    end for;
  end room;

  function shelteredAir "Full wind at the opening, sheltered one metre inside"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  protected
    Real inside,floorLevel,ceiling,s;
  algorithm
    (inside,floorLevel,ceiling) := room(r);
    s := if r[3]>=floorLevel and r[3]<=ceiling then max(0,min(1,inside)) else 0;
    v := (1-s*s*(3-2*s))*data[1:3];
  end shelteredAir;

  function decode "Extract a 10-bit elevation from an exact 50-bit word"
    input Real word;
    input Integer index;
    output Real height;
  protected
    Real chunk;
  algorithm
    chunk := floor(word/(1024.0^mod(index,5)));
    height := TerrainData.datum + TerrainData.resolution*(chunk-1024.0*floor(chunk/1024.0));
  end decode;

  function layeredSurface "Wheel support and nearest probe witness on finite decks and ramps"
    input Real r[3] "Wheel or probe centre, ENU";
    input Real terrain;
    input Real terrainNormal[3];
    input Real decks[:,9] "Top centre ENU, horizontal unit axis EN, half length and width, rise/run and vertical thickness";
    output Real height "Top surface below the wheel, independent of overhead clearance";
    output Real samplePoint[4] "Outward normal and signed perpendicular gap at the closest face";
  protected
    Real dx,dy,x,y,top,grade,normal[3],gap;
    Real ceiling[4];
    Boolean supported;
  algorithm
    height := terrain;
    samplePoint := cat(1,terrainNormal,{(r[3]-height)*terrainNormal[3]});
    ceiling := {0,0,-1,1e6};
    supported := false;
    for i in 1:size(decks,1) loop
      dx := r[1]-decks[i,1];
      dy := r[2]-decks[i,2];
      x := dx*decks[i,4]+dy*decks[i,5];
      y := dy*decks[i,4]-dx*decks[i,5];
      // Allow for rounded survey coordinates at joints between two slabs.
      if abs(x)<=decks[i,6]+0.001 and abs(y)<=decks[i,7]+0.001 then
        grade := decks[i,8];
        top := decks[i,3]+grade*x;
        normal := {-grade*decks[i,4],-grade*decks[i,5],1}/sqrt(1+grade*grade);
        // The slab centre separates top contact from underside contact even
        // after a probe has penetrated the face slightly.
        if r[3]>=top-0.5*decks[i,9] then
          if not supported or top>height then
            supported := true;
            height := top;
            samplePoint := cat(1,normal,{(r[3]-top)*normal[3]});
          end if;
        else
          gap := (top-decks[i,9]-r[3])*normal[3];
          if gap<ceiling[4] then
            ceiling := cat(1,-normal,{gap});
          end if;
        end if;
      end if;
    end for;
    if ceiling[4]<samplePoint[4] then
      samplePoint := ceiling;
    end if;
    annotation(Inline=false);
  end layeredSurface;

  function survey "Detailed ground inside the survey and its clamped perimeter"
    input Real r[3];
    output Real value;
    output Real normal[3];
  protected
    Real grid[TerrainData.words]=TerrainData.height;
    Real x,z,u,v,inside,floorLevel,spacing;
    Real ha,hb,hc,dx,dz;
    Integer i,j,a,b,c,cols,rows,offset;
  algorithm
    if TerrainData.extended and max(abs(r[1]),abs(r[2]))>TerrainData.width/2 then
      spacing := TerrainData.width/TerrainData.regionCells;
      cols := TerrainData.regionCols;
      rows := TerrainData.regionRows;
      offset := TerrainData.side*TerrainData.side;
      x := r[1]/spacing-TerrainData.regionLeft;
      z := -r[2]/spacing-TerrainData.regionTop;
    else
      cols := TerrainData.side;
      rows := TerrainData.side;
      spacing := TerrainData.width/(TerrainData.side-1);
      offset := 0;
      x := (0.5+r[1]/TerrainData.width)*(TerrainData.side-1);
      z := (0.5-r[2]/TerrainData.width)*(TerrainData.side-1);
    end if;
    x := min(cols-1,max(0,x));
    z := min(rows-1,max(0,z));
    i := min(cols-2,integer(floor(x)));
    j := min(rows-2,integer(floor(z)));
    u := x-i;
    v := z-j;
    a := offset+j*cols+i;
    b := a+cols+1;
    c := if u>=v then a+1 else a+cols;
    ha := decode(grid[div(a,5)+1],a);
    hb := decode(grid[div(b,5)+1],b);
    hc := decode(grid[div(c,5)+1],c);
    value := (1-max(u,v))*ha+min(u,v)*hb+abs(u-v)*hc;
    dx := if u>=v then hc-ha else hb-hc;
    dz := if u>=v then hb-hc else hc-ha;
    normal := {-dx,dz,spacing};
    normal := normal/sqrt(normal*normal);
    (inside,floorLevel,) := room(r);
    if inside>=0 then
      value := floorLevel;
      normal := {0,0,1};
    end if;
  end survey;

  function facet "Height and signed distance along the normal of the supporting triangle"
    input Real r[3];
    output Real value;
    output Real samplePoint[4];
  protected
    Real normal[3];
  algorithm
    (value,normal) := survey(r);
    (value,samplePoint) := layeredSurface(r,value,normal,TerrainData.decks);
  end facet;

  function ground "Elevation above the local datum"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := facet(r);
  end ground;

  function waterClearance "Minimum height of the supplied points above mapped inland water"
    input Real points[:,3];
    output Real gap;
  protected
    Real faces[TerrainData.waterCount,9]=TerrainData.water;
    Real bottom=min(points[:,3]);
    Real west=min(points[:,1]),east=max(points[:,1]);
    Real south=min(points[:,2]),north=max(points[:,2]);
    Real ax,ay,bx,by,cx,cy,det,u,v;
  algorithm
    gap := Modelica.Constants.inf;
    for i in 1:TerrainData.waterCount loop
      if bottom-max(faces[i,3:3:9])<gap and
          west<=max(faces[i,1:3:7]) and east>=min(faces[i,1:3:7]) and
          south<=max(faces[i,2:3:8]) and north>=min(faces[i,2:3:8]) then
        ax := faces[i,1];
        ay := faces[i,2];
        bx := faces[i,4]-ax;
        by := faces[i,5]-ay;
        cx := faces[i,7]-ax;
        cy := faces[i,8]-ay;
        det := bx*cy-by*cx;
        if abs(det)>0 then
          for j in 1:size(points,1) loop
            u := ((points[j,1]-ax)*cy-(points[j,2]-ay)*cx)/det;
            v := ((points[j,2]-ay)*bx-(points[j,1]-ax)*by)/det;
            if u>=0 and v>=0 and u+v<=1 then
              gap := min(gap,points[j,3]-((1-u-v)*faces[i,3]+u*faces[i,6]+v*faces[i,9]));
            end if;
          end for;
        end if;
      end if;
    end for;
    annotation(Inline=false);
  end waterClearance;

  function freeSurface "Water elevation at the altimeter, independent of solid decks"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := -waterClearance([r[1],r[2],0]);
  end freeSurface;

  function contactPatch "Skids share the support plane even on sloped ground"
    extends Rumoca.Simulation.Robotics.Fields.SurfaceSamples;
  algorithm
    for k in 1:size(points,1) loop
      (,surface[k,:]) := facet(points[k,:]);
    end for;
    annotation(Inline=false);
  end contactPatch;
equation
  data[1:3] = weatherWind;
end World;
