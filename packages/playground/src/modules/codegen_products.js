// The workspace has one mutable file map. Keep render and both persistence
// boundaries in the same per-workspace queue, including overlapping roots.
const queues = new WeakMap();

async function digest(text) {
    const bytes = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(text));
    return Array.from(new Uint8Array(bytes), b => b.toString(16).padStart(2, '0')).join('');
}

function relativeParts(path) {
    if (typeof path !== 'string' || !path.trim() || path !== path.trim()
        || /^(?:[a-z]+:|[\\/])/i.test(path) || path.includes('\0')) {
        throw new Error(`Invalid virtual output path: ${path}`);
    }
    return path.replaceAll('\\', '/').split('/').filter(part => part && part !== '.');
}

export function scenarioOutputRoot(scenario, configured) {
    const dir = scenario.split('/').slice(0, -1);
    for (const part of relativeParts(configured)) {
        if (part !== '..') dir.push(part);
        else if (dir.length) dir.pop();
        else throw new Error('Output directory escapes the workspace');
    }
    return dir.join('/') || '.';
}

function destination(root, path) {
    const parts = relativeParts(path);
    if (!parts.length || parts.includes('..') || parts.includes('rumoca-products')) {
        throw new Error(`Invalid target output path: ${path}`);
    }
    return [...(root === '.' ? [] : root.split('/')), ...parts].join('/');
}

async function invalidate(fs, root, owner, receipt, hooks) {
    hooks.capture();
    const raw = fs.getFileContent(receipt);
    if (raw === null) return;
    const record = JSON.parse(raw);
    if (record?.version !== 1 || record.owner !== owner || !Array.isArray(record.files)) {
        throw new Error('Unrecognized product receipt');
    }
    const prior = new Map();
    const edited = [];
    for (const entry of record.files) {
        const path = destination(root, entry.path);
        if (prior.has(path) || !/^[0-9a-f]{64}$/.test(entry.sha256)) {
            throw new Error('Invalid product receipt');
        }
        prior.set(path, fs.getFileContent(path));
    }
    const removals = new Map();
    await Promise.all(record.files.map(async entry => {
        const path = destination(root, entry.path);
        const text = prior.get(path);
        if (text === null) return;
        if (typeof text === 'string' && await digest(text) === entry.sha256) removals.set(path, text);
        else edited.push(path);
    }));
    hooks.capture();
    if (raw !== fs.getFileContent(receipt)) throw new Error('Product receipt changed');
    for (const [path, text] of prior) {
        if (fs.getFileContent(path) !== text || (text !== null && fs.getFileEntry(path)?.sourceKind !== 'workspace')) {
            removals.delete(path);
            edited.push(path);
        }
    }
    removals.set(receipt, raw);
    fs.commitProducts(removals, new Map());
    hooks.removed(removals);
    await hooks.persist();
    if (edited.length) throw new Error(`Preserved modified products: ${edited.join(', ')}`);
}

async function run(fs, identity, render, hooks) {
    const { scenario, model, target, root } = identity;
    if (!scenario || !model || !target || !root || scenarioOutputRoot('root', root) !== root) {
        throw new Error('Incomplete product identity');
    }
    const owner = JSON.stringify([scenario, model, target, root]);
    const receipt = (root === '.' ? '' : root + '/') + 'rumoca-products/' + await digest(owner) + '.json';
    hooks.assertCurrent();
    await invalidate(fs, root, owner, receipt, hooks);
    hooks.assertCurrent();
    const files = await render();
    if (!Array.isArray(files) || files.length === 0) throw new Error('Target renderer returned no files');
    const writes = new Map();
    const entries = await Promise.all(files.map(async file => {
        const path = destination(root, file?.path);
        if (writes.has(path) || typeof file.content !== 'string') throw new Error(`Invalid or duplicate output: ${path}`);
        writes.set(path, file.content);
        return { path: file.path, sha256: await digest(file.content) };
    }));
    const paths = [...writes.keys()];
    writes.set(receipt, JSON.stringify({ version: 1, owner, files: entries }));
    hooks.capture();
    hooks.assertCurrent();
    fs.commitProducts(new Map(), writes);
    try {
        await hooks.persist();
        hooks.assertCurrent();
    } catch (error) {
        hooks.capture();
        const undo = new Map([...writes].filter(([path, content]) =>
            fs.getFileEntry(path)?.sourceKind === 'workspace' && fs.getFileContent(path) === content));
        fs.commitProducts(undo, new Map());
        hooks.removed(undo);
        await hooks.persist();
        throw error;
    }
    return paths;
}

export function publishScenarioProducts(fs, identity, render, hooks) {
    const previous = queues.get(fs) ?? Promise.resolve();
    const pending = previous.then(() => run(fs, identity, render, hooks));
    queues.set(fs, pending.catch(() => {}));
    return pending;
}
