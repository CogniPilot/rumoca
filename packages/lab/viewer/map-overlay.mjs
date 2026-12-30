// The map overlay a player chooses: an image file laid over west, east, south and north metres of the world, such
// as a drawing of the island. It starts at the built-in island chart's bounds, and is kept in this browser (up to
// 2 MB as a data URL) so it is there the next time; it is never sent anywhere.
const key = 'ocean-map-overlay-v1', largest = 2 * 1024 * 1024;

/** The overlay's bounds and opacity when they are usable, else nothing. */
export function overlayBounds({west, east, south, north, opacity}) {
  const values = [west, east, south, north].map(Number), alpha = Number(opacity);
  if (!values.every(Number.isFinite) || values.some(value => Math.abs(value) > 1e6)) return;
  const [w, e, s, n] = values;
  if (!(e > w && n > s && alpha > 0 && alpha <= 1)) return;
  return {west: w, east: e, south: s, north: n, opacity: alpha};
}

const imageOf = source => new Promise((resolve, reject) => {
  const image = new Image();
  image.onload = () => resolve(image);
  image.onerror = () => reject(new Error('That file is not an image this browser can show.'));
  image.src = source;
});
const read = file => new Promise((resolve, reject) => {
  const reader = new FileReader();
  reader.onload = () => resolve(reader.result);
  reader.onerror = () => reject(reader.error);
  reader.readAsDataURL(file);
});

/** Wire the map's overlay form to `chart` (from harborMap). `$` finds an element by id. */
export function mapOverlay($, chart) {
  const form = $('mapOverlayForm'), button = $('mapOverlayButton'), status = $('mapOverlayStatus');
  const fields = ['West', 'East', 'South', 'North'].map(side => $('mapOverlay' + side));
  let source;
  const say = text => { status.textContent = text; };
  function fill(bounds) {
    fields.forEach((field, i) => { field.value = [bounds.west, bounds.east, bounds.south, bounds.north][i]; });
    if (bounds.opacity) $('mapOverlayOpacity').value = bounds.opacity;
  }
  async function show(saved) {
    const bounds = overlayBounds(saved);
    if (!bounds || typeof saved.source !== 'string') return;
    chart.overlay({...bounds, image: await imageOf(saved.source)});
    source = saved.source;
    fill(bounds);
  }
  try { const saved = JSON.parse(localStorage.getItem(key) ?? 'null'); if (saved) show(saved).catch(() => {}); } catch {}
  button.onclick = () => {
    form.hidden = !form.hidden;
    button.setAttribute('aria-expanded', String(!form.hidden));
    if (!form.hidden && !fields[0].value) fill(chart.islandBounds());
  };
  form.onsubmit = async event => {
    event.preventDefault();
    try {
      const file = $('mapOverlayFile').files[0];
      if (file && file.size > largest) throw new Error('Choose an image of 2 MB or less.');
      const next = file ? await read(file) : source;
      if (!next) throw new Error('Choose an image first.');
      const bounds = overlayBounds({west: fields[0].value, east: fields[1].value, south: fields[2].value, north: fields[3].value, opacity: $('mapOverlayOpacity').value});
      if (!bounds) throw new Error('East must be greater than west and north greater than south.');
      chart.overlay({...bounds, image: await imageOf(next)});
      source = next;
      try { localStorage.setItem(key, JSON.stringify({...bounds, source})); say('Overlay shown and kept in this browser.'); }
      catch { say('Overlay shown. This browser could not keep it for next time.'); }
    } catch (error) { say(error.message); }
  };
  $('mapOverlayRemove').onclick = () => {
    chart.overlay(null); source = undefined;
    try { localStorage.removeItem(key); } catch {}
    say('Overlay removed.');
  };
}
