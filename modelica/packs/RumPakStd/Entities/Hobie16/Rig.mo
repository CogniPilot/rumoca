within RumPakStd.Entities.Hobie16;
package Rig "Sail attachment coordinates shared by water and land placements"
  constant Real pivot[2,3]=[0.381,0,0.97; 2.174,0,0.93]
    "Mast and forestay pivots in the rigged GLB";
  constant Real stocks[2,3]=[-2.545,1.02,.16;-2.545,-1.02,.16];
  constant Real tillerArm=.928 "Distance from a rudder stock to the crossbar joint";
  constant Real tillerHeight=.535;
  function cutClew "GLB jib vertex order with the lower corner trimmed under the clew plate"
    input Real panel[24,3];
    output Real cloth[25,3];
  protected
    Real tip[3],forward[3],up[3],along;
    constant Real angle=Modelica.Constants.pi/5;
  algorithm
    cloth[1:3,:]:=panel[1:3,:];
    cloth[4:23,:]:=panel[5:24,:];
    tip:=panel[4,:];
    forward:=panel[3,:]-tip;
    forward:=forward/max(1e-8,sqrt(forward*forward));
    up:=panel[8,:]-tip;
    up:=up-forward*(up*forward);
    up:=up/max(1e-8,sqrt(up*up));
    for i in 1:2 loop
      along:=if i==1 then -.076 else .078;
      cloth[23+i,:]:=tip+(.012*cos(angle)-along*sin(angle))*forward
        +(.012*sin(angle)+along*cos(angle))*up;
    end for;
  end cutClew;

  function sections "Transverse strips at the hydrostatic stations on each hull"
    input Real stations[6,6],fractions[4],offset;
    output Real points[12,8,3];
  protected
    Integer k;
    Real side,center;
  algorithm
    for i in 1:12 loop
      k:=1+mod(i-1,6);
      center:=if i<7 then offset else -offset;
      for j in 1:4 loop
        side:=fractions[j]*stations[k,2];
        points[i,5-j,:]:={stations[k,1],center-side,stations[k,2+j]};
        points[i,3+j,:]:={stations[k,1],center+side,stations[k,2+j]};
      end for;
      points[i,8,:]:=points[i,1,:];
    end for;
  end sections;

  constant Real toGltf[3,3]=[1,0,0;0,0,1;0,-1,0] "Authored Z-up node in the Y-up scene";
  function unit "Normalize a direction without a singular frame at an unloaded pin"
    input Real d[3],fallback[3];
    output Real n[3];
  algorithm
    n:=if d*d<1e-12 then fallback else d/sqrt(d*d);
  end unit;

  function tackleAxes "Groove and axle directions at a sheet tangent"
    input Real rise[3];
    input Boolean triple;
    output Real basis[3,3];
  protected
    Real up[3],fore[3],guide[3];
  algorithm
    up:=unit(rise,{0,0,1});
    guide:=if abs(up[1])>.9 then {0,1,0} else {1,0,0};
    fore:=unit(guide-up*(guide*up),{1,0,0});
    basis[:,1]:=if triple then cross(fore,up) else fore;
    basis[:,2]:=if triple then fore else cross(up,fore);
    basis[:,3]:=up;
  end tackleAxes;

  function tackle "Hinge, triple blocks, clew plate and two swivels in the hull frame"
    input Real path[3,9,3],blocks[2,3],cloth[24,3],hinge[3],swing[3,3],lift;
    output Real mount[6,3];
    output Real axes[6,3,3];
  protected
    Real lower[3],foot[3],leech[3],pin[3];
  algorithm
    mount[1,:]:=hinge;
    axes[1,:,:]:=swing*[cos(lift),0,sin(lift);0,1,0;-sin(lift),0,cos(lift)];
    mount[2:3,:]:=blocks;
    lower:=if path[1,2,3]>.02 then path[1,2,:] else blocks[2,:]-blocks[1,:];
    axes[2,:,:]:=tackleAxes(lower,true);
    axes[3,:,:]:=tackleAxes(path[1,9,:]-path[1,8,:],true);
    mount[4,:]:=cloth[4,:];
    foot:=unit(cloth[3,:]-cloth[4,:],{1,0,0});
    leech:=cloth[8,:]-cloth[4,:];
    leech:=unit(leech-foot*(leech*foot),{0,0,1});
    axes[4,:,1]:=foot;
    axes[4,:,2]:=leech;
    axes[4,:,3]:=cross(foot,leech);
    for side in 1:2 loop
      pin:=cloth[4,:]+axes[4,:,:]*{-.010,-.024,(2*side-3)*.012};
      axes[side+4,:,:]:=tackleAxes(path[side+1,9,:]-path[side+1,8,:],false);
      mount[side+4,:]:=pin-.031*axes[side+4,:,3];
    end for;
  end tackle;

  function sheetFalls "Route each catenary between its own pair of sheave rims"
    input Real path[3,9,3] "Solved spans relative to the lower pins";
    input Real mount[6,3],axes[6,3,3],jib[5,3],stack;
    output Real falls[10,9,3] "Body coordinates, forward left up";
  protected
    Real x,y,returnX,t,z,a[3],b[3],sag[3];
    Integer line,side,leg;
  algorithm
    z:=.5*stack-.033;
    for fall in 1:10 loop
      if fall<=6 then
        line:=1;
        x:=(div(fall-1,2)-1)*.018;
        y:=if mod(fall,2)==1 then .0255 else -.0255;
        returnX:=if fall>1 and mod(fall,2)==1 then x-.018 else x;
        a:=mount[2,:]+axes[2,:,:]*{returnX,y,z-(if fall==1 then .036 else 0)};
        b:=mount[3,:]+axes[3,:,:]*{x,y,-z};
      else
        side:=1+div(fall-7,2);
        leg:=mod(fall-7,2);
        line:=1+side;
        a:=jib[2*side+leg,:];
        b:=mount[4+side,:]+(2*leg-1)*.019*axes[4+side,:,1];
      end if;
      for i in 1:9 loop
        t:=(i-1)/8;
        sag:=path[line,i,:]-t*path[line,9,:];
        falls[fall,i,:]:=(1-t)*a+t*b+sag;
      end for;
    end for;
  end sheetFalls;

  function rudderSections "Nine chord stations per blade, ordered leading to trailing edge"
    input Real rudder;
    output Real points[36,3];
  protected
    constant Real chords[9,3]=[.10,-.06,.13;.05,-.04,.20;-.12,-.025,.25;-.32,-.045,.26;
      -.49,-.072,.23;-.62,-.10,.18;-.68,-.127,.12;-.705,-.158,.057;-.712,-.18,.011];
    Real along;
  algorithm
    for blade in 1:2 loop
      for row in 1:9 loop
        for edge in 1:2 loop
          along:=chords[row,2]-(edge-1)*chords[row,3];
          points[18*(blade-1)+2*(row-1)+edge,:]:=stocks[blade,:]+
            {along*cos(rudder),-along*sin(rudder),chords[row,1]};
        end for;
      end for;
    end for;
  end rudderSections;

  function moveTapes "Step the two hinges of each ribbon in the local sail frame"
    input Real previous[8,2,3,3],sites[12,6],gravity[2,3],air[2,6,3],clock,step;
    output Real state[8,2,3,3];
  protected
    Integer sail,k;
  algorithm
    for i in 1:8 loop
      sail:=if i<=4 then 1 else 2;
      k:=if i<=4 then i else i-4;
      state[i,:,:,:]:=Telltales.advanceRibbon(previous[i,:,:,:],sites[6*(sail-1)+k,1:3],sites[6*(sail-1)+k,4:6],
        gravity[sail,:],air[sail,k,:],clock,
        if previous[i,1,1,:]*previous[i,1,1,:]<1e-10 then -1 else step,
        1.8*(k-1)+.7*(sail-1));
    end for;
  end moveTapes;

  function sailFoot "The sewn foot follows the gooseneck and the entire length of the boom track"
    input Real vertices[40,3],hinge[3],boom[3,3],clewOffset;
    output Real cloth[40,3];
  algorithm
    cloth:=vertices;
    for j in 1:4 loop
      cloth[j,:]:=hinge-((j-1)*(2.743+clewOffset)/3)*boom[:,1];
    end for;
  end sailFoot;

  function tapePaths "The two faces have separate adhesive patches on the same cloth triangle"
    input Real state[8,2,3,3],panel[64,3],orientation[2,3,3];
    output Real pads[8,2,3] "Patch centre and outward face normal";
    output Real port[24,3],starboard[24,3] "Both edges of the three ribbon stations";
  protected
    // Coordinates of the round patches on the original, unloaded sail pattern.
    constant Integer first[4]={9,17,45,53};
    constant Real weights[8,2]=[.29755421,.43331880;.25886707,.47021800;
      .30924787,.43555094;.27196819,.47136548;
      .35139037,.46583240;.30614188,.49411311;
      .52152865,.46383661;.46093483,.49467353];
    Integer k,sail,a,row;
    Real span[3],edge[3],normal[3],len,face[3],centre[3],tangent[3],width[3],p[3,3];
  algorithm
    pads:=zeros(8,2,3);
    port:=zeros(24,3);
    starboard:=zeros(24,3);
    for pair in 1:4 loop
      a:=first[pair];
      edge:=panel[a+1,:]-panel[a,:];
      span:=panel[a+5,:]-panel[a,:];
      normal:=cross(edge,span);
      len:=sqrt(normal*normal);
      sail:=if pair<=2 then 1 else 2;
      normal:=if len>1e-8 then normal/len else orientation[sail,:,2];
      for side in 1:2 loop
        k:=2*pair-2+side;
        face:=(3-2*side)*normal;
        centre:=panel[a,:]+weights[k,1]*edge+weights[k,2]*span;
        pads[k,1,:]:=centre+.0015*face;
        pads[k,2,:]:=face;
        for j in 1:3 loop
          p[j,:]:=centre+.003*face+orientation[sail,:,:]*(state[k,1,j,:]-state[k,1,1,:]);
        end for;
        for j in 1:3 loop
          tangent:=p[min(3,j+1),:]-p[max(1,j-1),:];
          width:=cross(tangent,face);
          len:=sqrt(width*width);
          if len<1e-8 then
            width:=edge;
            len:=sqrt(edge*edge);
          end if;
          width:=width*((if j==1 then .00264 else .0055)/max(1e-8,len));
          row:=6*(pair-1)+2*j-1;
          if side==1 then
            port[row,:]:=p[j,:]-width;
            port[row+1,:]:=p[j,:]+width;
          else
            starboard[row,:]:=p[j,:]-width;
            starboard[row+1,:]:=p[j,:]+width;
          end if;
        end for;
      end for;
    end for;
  end tapePaths;
  annotation(Documentation(info="<html>
<p>The first pivot row locates the mast and the second the forestay. When preparing the jib,
<code>cutClew</code> expects 24 three-coordinate panel vertices in mesh order and returns 25
vertices after trimming the corner.</p>
</html>"));
end Rig;
