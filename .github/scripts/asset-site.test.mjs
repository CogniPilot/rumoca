import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';
import { address, files, headersFile, origin, served } from '../../packages/asset-site/site.mjs';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');
const run = (script, ...args) => new Promise(done => execFile(process.execPath, [join(repo, 'packages/asset-site', script), ...args],
  (error, stdout, stderr) => done({ code: error?.code ?? 0, text: stdout + stderr })));

// The built folder, and a local host for it that serves each file with the
// given headers, or with a change applied to the answer.
async function built(serve, use) {
  const out = join(mkdtempSync(join(tmpdir(), 'rumoca-asset-site-')), 'dist');
  assert.equal((await run('build.mjs', out)).code, 0);
  const server = createServer((request, response) => {
    const path = request.url.slice(1);
    let body;
    try { body = readFileSync(join(out, path)); } catch { response.writeHead(404).end(); return; }
    const answer = serve({ path, body, headers: { ...served } });
    response.writeHead(200, answer.headers).end(answer.body);
  });
  await new Promise(done => server.listen(0, '127.0.0.1', done));
  try {
    return await use(out, 'http://127.0.0.1:' + server.address().port);
  } finally {
    server.close();
    rmSync(join(out, '..'), { recursive: true, force: true });
  }
}

test('the asset site is built at addresses that name each file\'s bytes, with the rule file for its headers', async () => {
  await built(answer => answer, async out => {
    const manifest = JSON.parse(readFileSync(out + '.manifest.json', 'utf8'));
    assert.deepEqual(manifest, files.map(file => ({ path: address(file.bytes, file.name), bytes: file.bytes.length })));
    for (const { path } of manifest) {
      const digest = createHash('sha256').update(readFileSync(join(out, path))).digest('hex');
      assert.ok(path.startsWith(digest.slice(0, 16) + '/'), path);
    }
    assert.equal(readFileSync(join(out, '_headers'), 'utf8'), headersFile);
    assert.equal(headersFile, '/*\n  Access-Control-Allow-Origin: *\n  Cache-Control: public, max-age=31556952, immutable\n');
    assert.deepEqual(readdirSync(out, { recursive: true }).filter(name => !name.includes('/')).sort(),
      ['_headers', ...new Set(manifest.map(file => file.path.split('/')[0]))].sort());
  });
  assert.throws(() => address(Buffer.from('x'), '../x'), /is named with/);
});

test('the check passes on a host that serves the files as a page needs them, and names what is wrong otherwise', async () => {
  const outcome = serve => built(serve, (out, host) => run('check.mjs', out + '.manifest.json', host, '0'));
  const good = await outcome(answer => answer);
  assert.equal(good.code, 0, good.text);
  assert.match(good.text, /serves 1 file with access-control-allow-origin: \* and cache-control: public, max-age=31556952, immutable/);

  const without = name => answer => { delete answer.headers[name]; return answer; };
  const cases = [
    [without('access-control-allow-origin'), /is served with access-control-allow-origin: \(none\), not \*/],
    [answer => { answer.headers['cache-control'] = 'public, max-age=0, must-revalidate'; return answer; },
      /is served with cache-control: public, max-age=0, must-revalidate, not public, max-age=31556952, immutable/],
    [answer => { answer.body = Buffer.from('rumoca asset sitE\n'); return answer; }, /is not the file its address names/],
    [answer => { answer.body = Buffer.concat([answer.body, Buffer.from('more')]); return answer; }, /is 22 bytes, not 18/],
  ];
  for (const [serve, message] of cases) {
    const bad = await outcome(serve);
    assert.notEqual(bad.code, 0, bad.text);
    assert.match(bad.text, message);
  }
  // A file the host does not have.
  const missing = await built(answer => answer, async (out, host) => {
    rmSync(join(out, JSON.parse(readFileSync(out + '.manifest.json', 'utf8'))[0].path));
    return run('check.mjs', out + '.manifest.json', host, '0');
  });
  assert.notEqual(missing.code, 0);
  assert.match(missing.text, /answered 404/);
});

test('only a push to main deploys the asset site, and it names a missing setting', () => {
  const start = ci.indexOf('\n  deploy-assets:\n');
  const job = ci.slice(start, ci.indexOf('\n  playground:\n', start));
  assert.match(job, /\n    if: github\.event\.action != 'closed' && github\.event_name == 'push' && github\.ref == 'refs\/heads\/main'\n/);
  // The token reaches one step, the deployment, and no other job.
  assert.equal(ci.split('secrets.CLOUDFLARE_API_TOKEN').length, 2);
  const deploy = job.slice(job.indexOf('      - name: Deploy the asset site\n'), job.indexOf('      - name: Check the asset site'));
  assert.match(deploy, /CLOUDFLARE_API_TOKEN: \$\{\{ secrets\.CLOUDFLARE_API_TOKEN \}\}/);
  assert.match(deploy, /CLOUDFLARE_ACCOUNT_ID: \$\{\{ vars\.CLOUDFLARE_ACCOUNT_ID \}\}/);
  assert.match(deploy, /::error::The repository secret CLOUDFLARE_API_TOKEN is not set/);
  assert.match(deploy, /::error::The repository variable CLOUDFLARE_ACCOUNT_ID is not set/);
  assert.match(deploy, /npx --no-install wrangler deploy\n/);
  assert.ok(!/echo[^\n]*\$CLOUDFLARE_API_TOKEN|echo[^\n]*\$\{CLOUDFLARE_API_TOKEN/.test(job), 'the token is never printed');
  assert.match(job, /persist-credentials: false/);
  // Deployments run one at a time, and a commit main has moved past deploys nothing.
  assert.match(job, /\n    concurrency:\n      group: deploy-assets\n      cancel-in-progress: false\n/);
  const guard = job.indexOf('      - name: Check whether this commit is still main\'s head\n        id: main-head\n');
  assert.ok(guard > 0 && guard < job.indexOf('actions/checkout'), 'the guard is the first step');
  assert.match(job, /if \[\[ "\$main_sha" != "\$GITHUB_SHA" \]\]; then\n            echo "superseded=true" >> "\$GITHUB_OUTPUT"/);
  for (const name of ['Build the asset site', 'Deploy the asset site', 'Check the asset site as a page would fetch it']) {
    assert.ok(job.includes(`      - name: ${name}\n        if: steps.main-head.outputs.superseded != 'true'\n`), name);
  }
  assert.match(job, /node packages\/asset-site\/check\.mjs packages\/asset-site\/dist\.manifest\.json\n/);
  // The deployed name and folder are the ones the build writes, and the address is the one the check asks.
  const wrangler = readFileSync(join(repo, 'packages/asset-site/wrangler.jsonc'), 'utf8');
  assert.match(wrangler, /"name": "rumoca-assets"/);
  assert.match(wrangler, /"directory": "\.\/dist"/);
  assert.match(job, /node packages\/asset-site\/build\.mjs packages\/asset-site\/dist\n/);
  assert.match(origin, /^https:\/\/rumoca-assets\.[a-z0-9-]+\.workers\.dev$/);
});

test('every library file the asset manifest names is there, with its bytes, digest, sums line and attribution', async () => {
  const { loadManifest, resourceProblems } = await import('../../packages/asset-site/resources.mjs');
  const manifest = loadManifest();
  const resources = manifest.entries.filter(entry => entry.home === 'resources');
  assert.ok(resources.length > 0);
  assert.deepEqual(resourceProblems(manifest), []);
  // The library ships what a model reads; the site holds only generated outputs.
  for (const entry of resources) assert.match(entry.path, /^modelica\//, entry.name);
  assert.deepEqual(manifest.entries.filter(entry => entry.home === 'site' && entry.kind !== 'generated'), []);
});

test('the resources check names each way a library file can be wrong', async () => {
  const { resourceProblems } = await import('../../packages/asset-site/resources.mjs');
  const root = mkdtempSync(join(tmpdir(), 'rumoca-asset-resources-'));
  try {
    const { mkdirSync, writeFileSync } = await import('node:fs');
    mkdirSync(join(root, 'lib/w'), { recursive: true });
    const bytes = Buffer.from('mesh');
    const sha256 = createHash('sha256').update(bytes).digest('hex');
    writeFileSync(join(root, 'lib/w/a.glb'), bytes);
    writeFileSync(join(root, 'lib/ATTRIBUTION.md'), 'credit');
    writeFileSync(join(root, 'lib/SHA256SUMS'), sha256 + '  w/a.glb\n');
    const entry = { name: 'w/a.glb', home: 'resources', path: 'lib/w/a.glb', sha256, bytes: 4, license: 'CC-BY-4.0', attribution: 'lib/ATTRIBUTION.md' };
    const problems = change => resourceProblems({ entries: [{ ...entry, ...change }] }, root);
    assert.deepEqual(problems({}), []);
    assert.match(problems({ path: 'lib/w/b.glb' }).join(), /w\/a\.glb: lib\/w\/b\.glb is missing from the library/);
    assert.match(problems({ sha256: '0'.repeat(64) }).join(), /has SHA-256 [0-9a-f]{64}, not 0{64}/);
    assert.match(problems({ bytes: 5 }).join(), /is 4 bytes, not 5/);
    assert.match(problems({ license: undefined }).join(), /names no license/);
    assert.match(problems({ attribution: 'lib/w/NOTICE.md' }).join(), /its attribution lib\/w\/NOTICE\.md is missing/);
    writeFileSync(join(root, 'lib/SHA256SUMS'), '');
    assert.match(problems({}).join(), /lib\/SHA256SUMS does not list [0-9a-f]{64}  w\/a\.glb/);
    rmSync(join(root, 'lib/SHA256SUMS'));
    assert.match(problems({}).join(), /lib\/SHA256SUMS is missing/);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
