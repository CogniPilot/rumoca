import {createHash} from 'node:crypto';
import {readFile, stat} from 'node:fs/promises';
import {largestFile} from '../asset-site/site.mjs';

// A host of the site refuses a file over `largestFile`. The locator of a
// wreck's current can be larger: it is then published in parts, and the record
// that names it lists them in order, each with its digest (fileParts). The
// viewer joins them (wreck-field-bytes.mjs).
const record = /^assets\/wreck-flow\/mesh-inspection\/[^/]+-game\.json$/;

/** Replaces each too large locator in `entries`, the site's files by path, with its parts. */
export async function splitLocators(entries, limit = largestFile) {
  for (const [path, entry] of [...entries]) {
    if (!record.test(path)) continue;
    const game = JSON.parse(await readFile(entry.file, 'utf8'));
    const folder = path.slice(0, path.lastIndexOf('/') + 1), {source, file} = entries.get(folder + game.file) ?? {};
    if (!file) throw new Error(path + ' names ' + game.file + ', which the site does not hold.');
    if ((await stat(file)).size <= limit) continue;
    const whole = await readFile(file), fileParts = [];
    entries.delete(folder + game.file);
    for (let start = 0; start < whole.length; start += limit) {
      const bytes = whole.subarray(start, start + limit), name = game.file + '.part' + (fileParts.length + 1);
      entries.set(folder + name, {source, bytes: () => bytes});
      fileParts.push({file: name, sha256: createHash('sha256').update(bytes).digest('hex')});
    }
    entries.set(path, {source: entry.source, text: async () => JSON.stringify({...game, fileParts})});
  }
}
