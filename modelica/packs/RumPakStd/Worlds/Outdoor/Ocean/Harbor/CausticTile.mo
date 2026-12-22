within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
model CausticTile "Bake periodic sunlight flux through a wavy water surface"
  parameter Integer size(min=1)=256;
  input Real refractiveIndex(min=1)=1.333;
  output Real pixels[size*size] "Byte intensities in row-major order";

  function raster
    input Integer size;
    input Real refractiveIndex;
    output Real pixels[size*size];
  protected
    constant Real period=12, depth=5, tau=6.283185307179586;
    constant Real modes[5,4]=[1,2,.040,.13;3,-1,.026,2.10;2,3,.018,3.40;
      0,5,.010,1.30;6,-2,.007,1.80];
    Real density[size*size], kx[5], ky[5];
    Real spacing, eta, east, north, dx, dy, gradient, nz, bend, distance, u, v, a, b;
    Real wx[2], wy[2];
    Integer i, j, cell;
  algorithm
    spacing:=period/size;
    eta:=1/refractiveIndex;
    kx:=tau*modes[:,1]/period;
    ky:=tau*modes[:,2]/period;
    density:=zeros(size*size);
    for y in 0:2*size-1 loop
      north:=(0.25+0.5*y)*spacing;
      for x in 0:2*size-1 loop
        east:=(0.25+0.5*x)*spacing;
        dx:=0;
        dy:=0;
        for mode in 1:5 loop
          gradient:=modes[mode,3]*cos(kx[mode]*east+ky[mode]*north+modes[mode,4]);
          dx:=dx+gradient*kx[mode];
          dy:=dy+gradient*ky[mode];
        end for;
        nz:=1/sqrt(1+dx*dx+dy*dy);
        bend:=sqrt(1-eta*eta*(1-nz*nz))-eta*nz;
        distance:=depth/(eta+bend*nz);
        u:=(east+distance*bend*dx*nz)/spacing;
        v:=(north+distance*bend*dy*nz)/spacing;
        i:=integer(floor(u));
        j:=integer(floor(v));
        a:=u-i;
        b:=v-j;
        wx:={1-a,a};
        wy:={1-b,b};
        for row in 0:1 loop
          for column in 0:1 loop
            cell:=1+mod(j+row,size)*size+mod(i+column,size);
            density[cell]:=density[cell]+0.25*wy[row+1]*wx[column+1];
          end for;
        end for;
      end for;
    end for;
    for cell in 1:size*size loop
      pixels[cell]:=min(255,floor(255*0.13*density[cell]+0.5));
    end for;
  end raster;
equation
  pixels=raster(size,refractiveIndex);
end CausticTile;
