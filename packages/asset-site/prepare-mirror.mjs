import {readFile, readdir, stat, writeFile} from 'node:fs/promises';
import {join, relative, resolve, sep} from 'node:path';
import {largestFile} from './site.mjs';

const [folder] = process.argv.slice(2);
if (!folder) throw Error('Usage: node packages/asset-site/prepare-mirror.mjs EXTRACTED_PAGES_FOLDER');

const root = resolve(folder);
for (const page of ['index.html', 'sim/index.html', 'library/index.html', 'user-guide/index.html', 'dev-guide/index.html']) {
  if (!(await stat(join(root, page)).catch(() => null))?.isFile()) {
    throw Error('The Pages artifact is missing ' + page);
  }
}

const files = (await readdir(root, {recursive: true, withFileTypes: true})).filter(entry => entry.isFile());
const hasNotFound = files.some(entry => entry.parentPath === root && entry.name === '404.html');
const fileCount = files.length + Number(!hasNotFound);
const maxFiles = 20_000;
if (fileCount > maxFiles) throw Error(`Cloudflare permits ${maxFiles} static files on the Free plan, found ${fileCount}.`);

const backupSite = 'https://cognipilot.github.io/rumoca/';
const backupLink = page => `<a href="${new URL(page, backupSite)}" style="color:inherit;text-decoration:underline">Open GitHub Pages backup</a>`;

async function addSimulatorBackup(path) {
  const page = relative(root, path).split(sep).join('/');
  if (!/^sim\/[^/]+\.html$/.test(page)) return;
  const html = await readFile(path, 'utf8');
  const target = ['sim/index.html', 'sim/indianapolis.html'].includes(page) ? 'sim/' : page;
  const startupRetry = /<button id="startupRetry"[^>]*>[^<]*<\/button>/;
  if (startupRetry.test(html)) {
    await writeFile(path, html.replace(startupRetry, button => button + `\n<p>${backupLink(target)}</p>`));
  } else if (page === 'sim/index.html') {
    await writeFile(path, html.replace('</header>', `${backupLink(target)}</header>`));
  }
}

const redirects = [];
for (const entry of files) {
  const path = join(entry.parentPath, entry.name);
  if ((await stat(path)).size > largestFile) {
    throw Error('Cloudflare cannot serve a static file larger than 25 MiB: ' + relative(root, path));
  }
  await addSimulatorBackup(path);
  if (entry.name !== 'index.html') continue;
  const directory = relative(root, entry.parentPath);
  const url = directory ? '/' + directory.split(sep).map(encodeURIComponent).join('/') : '';
  if (url) redirects.push(`${url} ${url}/ 308`);
  redirects.push(`${url}/ ${url}/index.html 200`);
}

const maxRedirects = 2_000;
if (redirects.length > maxRedirects) throw Error(`Cloudflare permits ${maxRedirects} static redirect rules, generated ${redirects.length}.`);
// Preserve directory URLs and explicit .html URLs. Simulator world selection
// uses the latter to identify a world, so Wrangler's HTML redirects are disabled.
await writeFile(join(root, '_redirects'), redirects.sort().join('\n') + '\n', {flag: 'wx'});
if (!hasNotFound) {
  await writeFile(join(root, '404.html'), `<!doctype html><html lang="en"><meta charset="utf-8">
<title>Rumoca page unavailable</title><h1>This Rumoca page is unavailable</h1><p>${backupLink('')}</p></html>\n`);
}
console.log(`Prepared ${fileCount} static files and ${redirects.length} rules for Cloudflare.`);
