import {refuseOversized} from './site.mjs';

// Refuses folders about to be published that hold a file the host will not serve.
const folders = process.argv.slice(2);
if (!folders.length) throw new Error('Usage: node packages/asset-site/check-file-sizes.mjs FOLDER...');
await refuseOversized(...folders);
console.log('Every file is within the host\'s limit for one file.');
