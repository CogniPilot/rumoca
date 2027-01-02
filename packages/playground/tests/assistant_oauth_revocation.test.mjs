import test from 'node:test';
import assert from 'node:assert/strict';
import { createOAuthPkceStrategy, REQUIRED_SCOPE } from '../src/modules/assistant/auth/oauth_pkce.js';

const TOKEN_KEY = 'oauth:openai:tokens';
function fixture() {
    const entries = new Map([[TOKEN_KEY, { accessToken: 'old', refreshToken: 'old-refresh', expiresAt: 0 }]]);
    const store = {
        async get(key) { return entries.get(key) ?? null; },
        async atomic(keys, update) {
            const values = new Map(keys.map(key => [key, entries.get(key) ?? null]));
            const change = update(values);
            for (const [key, value] of change.set ?? []) entries.set(key, value);
            for (const key of change.delete ?? []) entries.delete(key);
            if (change.deletePrefix) {
                for (const key of entries.keys()) if (key.startsWith(change.deletePrefix)) entries.delete(key);
            }
            return change.result;
        },
    };
    let release;
    let refreshStarted;
    const started = new Promise(resolve => { refreshStarted = resolve; });
    const delayed = new Promise(resolve => { release = resolve; });
    const oauth = {
        None: () => null,
        customFetch: Symbol(),
        async refreshTokenGrantRequest() { refreshStarted(); return delayed; },
        async processRefreshTokenResponse() {
            return { access_token: 'new', refresh_token: 'new-refresh', expires_in: 60, scope: REQUIRED_SCOPE };
        },
    };
    const options = {
        config: { openaiApiBase: 'https://example.invalid', openaiIssuer: 'https://example.invalid', openaiTokenUrl: 'https://example.invalid/token' },
        signIn: { mode: 'hosted', clientId: 'mock' },
        store, sdkLoader: async () => ({ oauth }), locks: null,
        pendingStorage: { removeItem() {} },
    };
    return { strategy: () => createOAuthPkceStrategy(options), store, started, release, entries };
}

for (const action of ['signOut', 'forget']) {
    test(`late refresh cannot recreate credentials after ${action} in another tab`, async () => {
        const f = fixture();
        const inFlight = f.strategy().getAccessToken();
        await f.started;
        await f.strategy()[action]();
        f.release();
        await assert.rejects(inFlight, /removed/);
        assert.equal(await f.store.get(TOKEN_KEY), null);
        assert.equal([...f.entries.keys()].filter(key => key.startsWith('oauth:openai:')).length, 0);
    });
}

test('assistant config validator refuses invalid descriptor and calls workspace authority', async () => {
    const { createAssistantHost } = await import('../src/modules/assistant/host.js');
    const calls = [];
    const host = createAssistantHost({
        isScenarioPath: path => path.endsWith('scenario.toml'),
        sendScenarioCommand: async (command) => {
            calls.push(command);
            if (command === 'rumoca.scenario.getScenarioConfigFull') return {ok: true, descriptor: {ok: false, error:'invalid typed marker'}};
            throw new Error('unexpected scenario command');
        },
        sendWorkspaceCommand: async (command, payload) => {
            calls.push(command);
            if (JSON.parse(payload.workspaceSources)[payload.focusPath] === 'source_roots=["Lib"]') return ['Lib'];
            throw new Error('malformed workspace config');
        },
    });
    assert.deepEqual(await host.validateConfig('rumoca-scenario.toml', 'bad'), {ok:false,error:'invalid typed marker'});
    assert.deepEqual(await host.validateConfig('rumoca-workspace.toml', 'bad'), {ok:false,error:'malformed workspace config'});
    assert.deepEqual(calls, ['rumoca.scenario.getScenarioConfigFull','rumoca.workspace.effectiveSourceRoots']);
    assert.deepEqual(await host.validateConfig('rumoca-workspace.toml', 'source_roots=["Lib"]'), {ok:true});
});
