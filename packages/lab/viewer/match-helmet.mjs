import {sceneKit as T} from './frames.mjs';

export function helmetLayer(root,runtime,signal){
  let canvas,ctx,pass,selected;
  const point=new T.Vector3();
  function release(){
    ctx?.unconfigure?.();
    canvas?.remove();
  }
  signal.addEventListener('abort',release,{once:true});
  function attach(output){
    release();
    canvas=document.createElement('canvas');
    canvas.className='match-helmet';
    canvas.setAttribute('aria-hidden','true');
    root.append(canvas);
    selected=output;
    ctx=output && canvas.getContext('webgpu');
    pass=ctx && output;
    if(pass)ctx.configure({device:pass.device,format:'rgba8unorm',alphaMode:'premultiplied'});
    else ctx=canvas.getContext('2d');
  }
  const dock=root.closest('main')?.querySelector('.session-dock');
  const drawer=dock?.querySelector('.session-drawer');
  return (markers,width,height,camera,angles,api,output)=>{
    if(!markers || !api || output===null){if(canvas)canvas.hidden=true;return;}
    if(output?.ready?.()===false)return;
    if(!canvas || selected!==output)attach(output);
    const rect=dock?.getBoundingClientRect();
    const top=drawer?.getBoundingClientRect().top||rect?.top||height;
    const rows=markers.contactRows();
    new Float32Array(api.memory.buffer,api.visor_contacts(),rows.length).set(rows);
    camera.getWorldDirection(point);
    const [bearing,offset,w,h,sx,sy]=runtime.visorView(point.x,point.z,angles?.offset??0,width,height,devicePixelRatio);
    const ptr=api.visor_draw(width,height,rect?.right||0,top,bearing,offset,rows.length,w,h,sx,sy,!!pass);
    const size=api.visor_size();
    if(!size){if(canvas)canvas.hidden=true;return;}
    canvas.hidden=false;
    if(canvas.width!==w||canvas.height!==h){
      canvas.width=w;canvas.height=h;
    }
    if(pass)pass.overlay(ctx,new Uint8Array(api.memory.buffer,ptr,size));
    else ctx.putImageData(new ImageData(new Uint8ClampedArray(api.memory.buffer,ptr,size),w,h),0,0);
  };
}
