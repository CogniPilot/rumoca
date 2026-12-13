import {buildTunnelShell} from './yru-tunnel-facility.mjs';

// Metres. +X follows the jet, +Z is up. X=0 is the published model station.
export const testSection=Object.freeze({
  width:7,height:3.5,sidewallEnd:-3.5,roofEnd:2.25,floorEnd:2.25,
  plateWidth:2.44,plateThickness:.009,plateTop:.6,yaw:19*Math.PI/180,
  mainsailTop:2.845,genoaTop:2.470,dynamicPressure:32.5,turbulenceIntensity:.03,
});

export const finishes=Object.freeze({
  floor:0x466c86,wall:0xc0966b,beam:0x215380,edge:0xbac1bd,
  concrete:0x6c716e,vane:0xe2dccb,housing:0x397ba6,blade:0xbd9526,screen:0x69706b,sign:0xf3eee4,
  deck:0xeee8da,wood:0xbb9b6e,black:0x22282e,sail:0x828482,cable:0x9ea6a6,
  tape:0x807f78,tap:0x363635,pvc:0xb7c8cb,manifold:0x343b40,band:0xc7b99a,
});

// Viola, Gauvain and Flay (2010), AC33 rigid sail pressure taps, foot to head.
// https://www.flair.monash.edu.au/intranet/proceedings/17afmc_proceedings/PDF/242_Paper.pdf
export const tapCounts=Object.freeze({Mainsail:[14,13,11,9],Genoa:[15,11,8,7]});

export function yruFacilityParts(){
  const t=testSection,parts=[];
  const box=(name,at,size,finish,yaw=0,group='fixture',tilt=0)=>parts.push({name,at,size,finish,yaw,group,tilt});
  const tube=(name,start,end,radius,finish='cable',group='fixture')=>parts.push({name,start,end,radius,finish,group});
  const surface=(name,positions,triangles,finish,group)=>parts.push({name,positions,triangles,finish,group});
  buildTunnelShell(t,{box,tube,surface});
  const cs=Math.cos(t.yaw),sn=Math.sin(t.yaw);
  const fixture=([x,y,z])=>[cs*x+sn*y,-sn*x+cs*y,z];
  const half=t.plateWidth/2,plateZ=t.plateTop-t.plateThickness/2;
  const slot=[-.24,-.04,-.24,.05];
  const plate=(x0,x1,y0,y1)=>box('Test plate',fixture([(x0+x1)/2,(y0+y1)/2,plateZ]),
    [x1-x0,y1-y0,t.plateThickness],'deck',-t.yaw);
  plate(-half,slot[0],-half,half);plate(slot[1],half,-half,half);
  plate(slot[0],slot[1],-half,slot[2]);plate(slot[0],slot[1],slot[3],half);
  tube('Recessed turntable',[0,0,-.011],[0,0,.004],1.43,'black');
  for(const x of [-.63,.56]){
    box('Pressure transducer case',fixture([x,.18,.093]),[.43,.30,.15],'black',-t.yaw, 'stations');
    box('Pressure transducer lid',fixture([x,.18,.174]),[.44,.31,.013],'manifold',-t.yaw,'stations');
    box('Pressure manifold',fixture([x,.11,.184]),[.28,.08,.019],'manifold',-t.yaw,'stations');
  }
  const main={
    name:'Mainsail',levels:[.670,1.05,1.48,1.91,2.36,t.mainsailTop],
    luff:[.01,0,.01,.025,.04,.07],chord:[.79,.74,.69,.57,.43,.33],camber:[.063,.063,.085,.072,.072,.055],
    angle:[.12,.13,.16,.19,.22,.24],taps:[1,2,3,4],
  };
  const genoa={
    name:'Genoa',levels:[t.plateTop,.93,1.30,1.69,2.10,t.genoaTop],
    luff:[-1.04,-.87,-.69,-.50,-.29,-.09],chord:[.92,.81,.66,.48,.27,.009],camber:[.091,.091,.128,.135,.12,.06],
    angle:[.09,.11,.14,.19,.22,.24],taps:[1,2,3,4],
  };
  for(const sail of [main,genoa]){
    const positions=[],triangles=[];
    function localPoint(row,u){
      const chord=sail.chord[row]*u,camber=sail.chord[row]*sail.camber[row]*4*u*(1-u);
      return [sail.luff[row]+chord*Math.cos(sail.angle[row]),-.08+chord*Math.sin(sail.angle[row])-camber,sail.levels[row]];
    }
    const point=(row,u)=>fixture(localPoint(row,u));
    const columns=13;
    for(let row=0;row<sail.levels.length;row++){
      for(let column=0;column<columns;column++)positions.push(point(row,column/(columns-1)));
      if(row)for(let column=0;column<columns-1;column++){
        const a=(row-1)*columns+column,b=a+columns;
        triangles.push([a,a+1,b+1],[a,b+1,b]);
      }
    }
    parts.push({name:sail.name,positions,triangles,finish:'sail',group:'sails'});
    for(const [section,row] of sail.taps.entries()){
      const tapePoints=[],tapeFaces=[];
      for(let n=0;n<columns;n++){
        const [x,y,z]=localPoint(row,n/(columns-1));
        tapePoints.push(fixture([x,y-.002,z-.012]),fixture([x,y-.002,z+.012]));
        if(n)tapeFaces.push([2*n-2,2*n,2*n+1],[2*n-2,2*n+1,2*n-1]);
      }
      parts.push({name:`${sail.name} section ${section+1} mask`,positions:tapePoints,triangles:tapeFaces,finish:'tape',group:'stations'});
    }
    const count=tapCounts[sail.name].reduce((sum,quantity)=>sum+quantity,0);
    for(let run=0;run<count;run++){
      const fraction=(run+.5)/count,fan=fraction-.5,isMain=sail===main;
      const [x,y,z]=localPoint(0,.03+.94*fraction);
      const entryX=isMain?-.095:-.194,entryY=(isMain?-.095:-.14)+.11*fan;
      const bank=Math.floor(run/3),row=run%3;
      const endX=(isMain?.56:-.63)+.016*(bank-(Math.ceil(count/3)-1)*.5),endY=.083+.019*row;
      const path=[
        [x,y,z+(isMain?0:.004)],
        [x-.02,y-.018,z+(isMain?-.024:.019)],
        [x+(entryX-x)*.44,y-.055,.634+row*.006],
        [entryX+.065,entryY-.035,.623+row*.003],
        [entryX,entryY,.589],
        [entryX+(isMain?.105:-.075),entryY-.038,.41+.09*fan],
        [endX+(isMain?-.18:.18),endY-.10,.23+row*.024],
        [endX,endY,.196],
      ];
      parts.push({name:`${sail.name} PVC pressure line ${run+1}`,path:path.map(fixture),radius:.0011,finish:'pvc',group:'stations'});
    }
  }
  // Four bolted steel legs carry the underside of the test plate on the rotary base.
  const base=.004, underside=t.plateTop-t.plateThickness, shoe=.014,rail=.055;
  for(const y of [-.76,.76]){
    box('Platform bearer',fixture([0,y,underside-rail/2]),[1.86,.075,rail],'edge',-t.yaw);
    for(const x of [-.77,.77]){
      box('Platform foot',fixture([x,y,base+shoe/2]),[.17,.17,shoe],'manifold',-t.yaw);
      const bottom=base+shoe,top=underside-rail;
      box('Platform leg',fixture([x,y,(bottom+top)/2]),[.068,.068,top-bottom],'edge',-t.yaw);
    }
  }
  return parts;
}
