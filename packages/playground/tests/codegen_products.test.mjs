import test from 'node:test';
import assert from 'node:assert/strict';
import { createWorkspaceFilesystem } from '../src/modules/workspace_fs.js';
import { publishScenarioProducts, scenarioOutputRoot } from '../src/modules/codegen_products.js';

const owner = {scenario:'models/rumoca-scenario.a.toml', model:'M', target:'c-ode', root:'models/a_out'};
const hooks = {capture(){},removed(){},persist(){},assertCurrent(){}};
const files = (...paths) => paths.map(path => ({path,content:'compiled'}));
const render = () => files('M.c','M.h');
const fail = () => { throw new Error('compiler refused'); };
const run = (fs, build=render, events=hooks) => publishScenarioProducts(fs,owner,build,events);

test('virtual output resolution distinguishes dot, parents, host paths and escapes', () => {
    assert.equal(scenarioOutputRoot(owner.scenario,'.'),'models');
    assert.equal(scenarioOutputRoot('scenario.toml','.'),'.');
    assert.equal(scenarioOutputRoot(owner.scenario,'../out'),'out');
    for (const invalid of ['../../out','/tmp/x','C:\\tmp','']) {
        assert.throws(() => scenarioOutputRoot(owner.scenario, invalid));
    }
});

test('profile owners survive snapshot reload and invalidate before a failed render', async () => {
    const fs = createWorkspaceFilesystem();
    const [c,h] = await run(fs);
    fs.setFile('models/a_out/keep','manual');
    const other = { ...owner, scenario:'models/rumoca-scenario.b.toml',root:'models/b_out' };
    const [b] = await publishScenarioProducts(fs,other,render,hooks);
    const restored = createWorkspaceFilesystem();
    restored.loadFileEntries(fs.snapshotArchiveEntries());
    await assert.rejects(run(restored, () => {
        assert.equal(restored.getFileContent(c),null);
        assert.equal(restored.getFileContent(h),null);
        fail();
    }),/compiler refused/);
    assert.equal(restored.getFileContent('models/a_out/keep'),'manual');
    assert.equal(restored.getFileContent(b),'compiled');
});

test('a captured pane edit survives and prevents a rerender, while unchanged products disappear', async () => {
    const fs = createWorkspaceFilesystem();
    const [c,h] = await run(fs);
    await assert.rejects(run(fs,fail,{ ...hooks,capture(){ fs.setFile(c,'user edit'); } }),/modified/);
    assert.equal(fs.getFileContent(c),'user edit');
    assert.equal(fs.getFileContent(h),null);
});

test('invalid batches never publish a prefix or replace a foreign destination', async () => {
    for (const batch of [['a','./a'],['a/b','a'],['a','a/b'],['a','../b'],['a','/b'],['a','keep'],['a','rumoca-products/x']]) {
        const fs = createWorkspaceFilesystem();
        fs.setFile('models/a_out/keep','untouched');
        const before = fs.snapshotArchiveEntries();
        await assert.rejects(run(fs,()=>files(...batch)));
        assert.deepEqual(fs.snapshotArchiveEntries(),before);
    }
});

test('a failed durable save rolls back new unedited products and preserves edits', async () => {
    const fs = createWorkspaceFilesystem();
    let count = 0;
    await assert.rejects(run(fs,render,{...hooks,persist(){
        if (!count++) {
            fs.setFile('models/a_out/M.c','edited');
            throw new Error('storage failed');
        }
    }}),/storage failed/);
    assert.equal(fs.getFileContent('models/a_out/M.c'),'edited');
    assert.equal(fs.getFileContent('models/a_out/M.h'),null);
    assert(!fs.listFiles().some(file => file.path.includes('rumoca-products')));
});

test('queued runs invalidate the immediately preceding publication', async () => {
    const fs = createWorkspaceFilesystem();
    const first = run(fs);
    const next = run(fs,fail);
    const [c] = await first;
    await assert.rejects(next,/compiler refused/);
    assert.equal(fs.getFileContent(c),null);
});
