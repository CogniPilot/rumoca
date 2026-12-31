// Data from the ONR Tumblehome workshop downloads (IIHR's measured records and
// open-water curves, the hull IGES and the W2025 propeller CAD) is not
// redistributed: those downloads state no terms of reuse. These are the
// workshop files' names, under any folder. The site refuses them whatever
// supplies them (site.mjs), and .github/scripts/withheld-data.test.mjs refuses
// them, their text and their bytes in the repository.
//
// The last name is that of three sounds of the pinned viewer, for which no
// terms of reuse are recorded: a diver's breath and two hull entries.
export const withheldNames = Object.freeze([
  /_EFD\.dat$/i, /open[_-]?water[^/]*\.(dat|json|csv|txt)$/i, /propeller_IIHR/i, /onrt_wo?_gap/i,
  /\.(igs|iges)$/i, /(onrt|w2025|tumblehome)[^/]*\.(stl|obj|ply|glb|gltf)$/i,
  /(^|\/)(diver-exhale|hull-entry-\d+)\.[^/]+$/i,
]);

// The records of the harbor traffic, manta ray and scuba diver models that train in open water: the
// variables of an FMI model, not an open-water curve. The exception names these three files and no others.
const openWaterModel = /^fmi3\/(HarborTraffic|MantaRay|ScubaDiver)OpenWater\.json$/;

export const withheldPath = path => !openWaterModel.test(path) && withheldNames.some(name => name.test(path));
