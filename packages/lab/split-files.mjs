import {createHash} from 'node:crypto';
import {readFile, stat} from 'node:fs/promises';
import {largestFile} from '../asset-site/site.mjs';

// A host of the site refuses a file over `largestFile`. A larger file is
// published in parts, and the record that names it lists them in order, each
// with its digest (fileParts). The viewer joins them (wreck-field-bytes.mjs).
// The locator of a wreck's current can be that large, and the planetary
// kernel is (site.mjs).
const locatorRecord = /^assets\/wreck-flow\/mesh-inspection\/[^/]+-game\.json$/;

/** Replaces each too large locator in `entries`, the site's files by path, with its parts. */
export async function splitLocators(entries, limit = largestFile) {
  for (const path of [...entries.keys()]) if (locatorRecord.test(path)) await splitRecorded(entries, path, limit);
}

/** Replaces the file that the record at `path` names with its parts when it is over `limit`. */
export async function splitRecorded(entries, path, limit = largestFile) {
  const entry = entries.get(path), record = JSON.parse(await readFile(entry.file, 'utf8'));
  const folder = path.slice(0, path.lastIndexOf('/') + 1), {source, file} = entries.get(folder + record.file) ?? {};
  if (!file) throw new Error(path + ' names ' + record.file + ', which the site does not hold.');
  if ((await stat(file)).size <= limit) return;
  const whole = await readFile(file), fileParts = [];
  entries.delete(folder + record.file);
  for (let start = 0; start < whole.length; start += limit) {
    const bytes = whole.subarray(start, start + limit), name = record.file + '.part' + (fileParts.length + 1);
    entries.set(folder + name, {source, bytes: () => bytes});
    fileParts.push({file: name, sha256: createHash('sha256').update(bytes).digest('hex')});
  }
  entries.set(path, {source: entry.source, text: async () => JSON.stringify({...record, fileParts})});
}
