const soleSphereCount = 26;
const maxContactCenters = 65;

function validCenters(centers, minimum = 0) {
  return Array.isArray(centers) && centers.length % 3 === 0 &&
    centers.length >= 3 * minimum && centers.length <= 3 * maxContactCenters &&
    centers.every(Number.isFinite);
}

export function walkingContactCenters({soleCenters, bodyContactCenters, contactCenters}) {
  // The CUDA hull runner expects its hull centers followed by the pelvis.
  if (validCenters(contactCenters, 1)) return {primary: contactCenters, secondary: [], hulls: true};
  // The sphere runner expects the pelvis immediately after the soles.
  if (!validCenters(soleCenters, soleSphereCount)) return null;
  const secondary = validCenters(bodyContactCenters) ? bodyContactCenters : [];
  if (soleCenters.length + secondary.length > 3 * maxContactCenters) return null;
  return {primary: soleCenters, secondary, hulls: false};
}

export function validWalkingSupport(planes) {
  return Array.isArray(planes) && planes.length % 4 === 0 &&
    planes.length >= 4 * (soleSphereCount + 1) && planes.length <= 4 * (maxContactCenters + 1) &&
    planes.every(Number.isFinite);
}
