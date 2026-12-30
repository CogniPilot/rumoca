// Data from the ONR Tumblehome workshop downloads (IIHR's measured records and
// open-water curves, the hull IGES and the W2025 propeller CAD) is not
// redistributed: those downloads state no terms of reuse. These are the
// workshop files' names, under any folder. The site refuses them whatever
// supplies them (site.mjs), and .github/scripts/withheld-data.test.mjs refuses
// them, their text and their bytes in the repository.
export const withheldNames = Object.freeze([
  /_EFD\.dat$/i, /open[_-]?water[^/]*\.(dat|json|csv|txt)$/i, /propeller_IIHR/i, /onrt_wo?_gap/i,
  /\.(igs|iges)$/i, /(onrt|w2025|tumblehome)[^/]*\.(stl|obj|ply|glb|gltf)$/i,
]);

export const withheldPath = path => withheldNames.some(name => name.test(path));
