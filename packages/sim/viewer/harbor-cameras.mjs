// Camera and aim in island coordinates. The beach views ride the tide.
export const beachViews = new Set(['surf','rocks','swash']);

// Waterline views give fine vertical control within one metre of the surface.
export function waterlineCameraHeight(height, surface) {
  const offset = height - surface;
  const fraction = Math.min(1, Math.abs(offset));
  return surface + offset * fraction ** 3 * (4 - 3 * fraction);
}

export const islandViews={
  dock:['Boat landing',-8,-44,5.3,-20,-35,1.5],
  waterline:['Waterline',-35,-53,0,-23,-15,0],
  parlor:['Keeper’s sitting room',-19.87,-13.96,5.34,-23.43,-11.57,4.83],
  quarters:['Keeper’s bedroom',-20.7,-14.41,8.12,-23.25,-12.04,7.55],
  tower:['Lighthouse stairs',-26.29,-13.25,5.27,-29.15,-13.22,5.57],
  lantern:['Lantern room',-28.36,-12.53,15.78,-29.77,-13.88,15.91],
  cove:['Sheltered harbor',-42,-65,31,-19,-36,1.8],
  lighthouse:['Lighthouse',-32,-39,8.1,-23,-14,9],
  boardwalk:['Island boardwalk',-22,-49,28,-23,-16,5.5],
  surf:['Beach surf',36.1,-5.5,1.44,38.7,.35,.22],
  swash:['Beach wash',40.2,-6,4.15,36.8,1,.25],
  rocks:['Rock pools',-34,-43,2.48,-31,-37,.65],
  island:['Island overview',-34,-78,69,0,-1,0],
  reef:['Fringing reef',-38.8,-36.5,-2.1,-42.9,-31.8,-1.86]
};
