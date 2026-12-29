import {layers,MapFootprint} from './gui-charts.mjs';
import {modelAssetUrl} from './worlds.mjs';

// Choose only the nested images needed to fill the view. A rotated square
// needs coverage out to the corners even when its north-up extent fits.
export function visibleImages(images, [east,north], halfWidth, halfHeight, angle=0) {
  const {west,south,right,top}=MapFootprint({east,north,halfWidth,halfHeight,angle});
  const result=[];
  for (const image of images) {
    const area=image.bounds;
    if (area.west>=right || area.east<=west || area.south>=top || area.north<=south) continue;
    result.push(image);
    if (area.west<=west && area.east>=right && area.south<=south && area.north>=top) break;
  }
  return result.reverse();
}

export function imageRect({west,east,north,south},project) {
  const [x,y]=project([west,north]);
  const [right,bottom]=project([east,south]);
  return [x,y,right-x,bottom-y];
}

export function worldChart(world,signal,redraw,grid) {
  const layer=layers[world.environment ?? world.model];
  if (!layer) return;
  const images=[layer,...layer.backdrops].map(bounds => {
    const image=new Image();
    image.alt='';
    image.draggable=false;
    image.decoding='async';
    image.addEventListener('error',()=>image.remove(),{once:true,signal});
    return {bounds,image};
  });
  async function request(item) {
    if (item.requested || signal.aborted) return;
    item.requested=true;
    const url=modelAssetUrl(world.id,item.bounds.file);
    const {image}=item;
    if (grid) {
      image.src=url;
      return;
    }
    // Decode the file off the render path. Drawing an HTMLImageElement or
    // copying it into an ImageBitmap can synchronously decode the full layer.
    try {
      const response=await fetch(url,{signal});
      if (!response.ok) return;
      const pixels=await createImageBitmap(await response.blob());
      if (signal.aborted) return pixels.close();
      item.pixels=pixels;
      signal.addEventListener('abort',()=>pixels.close(),{once:true});
    } catch {
      if (signal.aborted) return;
      image.src=url;
      try { await image.decode(); } catch { return; }
      if (signal.aborted) return;
      item.pixels=image;
    }
    redraw?.();
  }
  if (grid) for (const {image} of images.toReversed()) grid.append(image);
  return {...layer, draw(center,dx,dy,angle,project,paint) {
    const margin=grid ? 1 : 1.3;
    for (const item of visibleImages(images,center,dx*margin,dy*margin,angle)) request(item);
    const stack=visibleImages(grid ? images : images.filter(item=>item.pixels),center,dx,dy,angle);
    if (grid) for (const item of images) item.image.hidden=!stack.includes(item);
    for (const {image,pixels,bounds} of stack) paint(pixels ?? image,imageRect(bounds,project));
  }};
}
