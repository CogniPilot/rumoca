// Survey ENU metres. The camera approaches the aft deck from astern, passes
// the aft cabin door, rises into the wheelhouse and exits over the foredeck.
// Straight legs were checked against the cleaned CFD wall and fitted bed.
export const sternRoute = [
  [-10, .3, 2.5], [-5.6, .4, 2.3], [-4, .4, 1.9], [-3.8, .1, 1.9],
  [-2.4, 0, 1.8], [-1.9, -.2, 2.9], [-1.6, -.2, 3], [-.5, -.2, 3.2],
  [1.2, 0, 3.9], [1.3, 0, 3.9], [2.5, 0, 4.2], [3.4, 0, 4.2], [6.5, 0, 3.4],
];
// Concentrate interior seeds between the stern doorway and wheelhouse exit.
export const cabinPassage = sternRoute.slice(1, -1);
export function nearCabinRoute(x,y,z,route,radius){
  return route.some((b,i)=>{
    if(!i)return false;
    const a=route[i-1],dx=b[0]-a[0],dy=b[1]-a[1],dz=b[2]-a[2];
    const t=Math.max(0,Math.min(1,((x-a[0])*dx+(y-a[1])*dy+(z-a[2])*dz)/(dx*dx+dy*dy+dz*dz)));
    return (x-a[0]-t*dx)**2+(y-a[1]-t*dy)**2+(z-a[2]-t*dz)**2<=radius*radius;
  });
}

// Satil survey ENU. Approach the aft deck, descend through the deck opening,
// traverse the superstructure and emerge beside the forward deck.
export const satilRoute=[
  [-24,0,5.8],[-10,0,5.2],[-8.4,0,3],[-7,0,4.6],[-3.6,0,4.6],[-3.6,0,3.4],
  [-1,0,3.2],[2,0,3.4],[2,0,4.6],[4,0,5.8],[6,0,4],[9,.2,3.6],
  [9.8,.2,3.6],[9.8,.2,4.6],[9.8,.8,5.2],[9.8,1.6,5.2],[11,3.8,4.8],[15,5,5.2],
];
