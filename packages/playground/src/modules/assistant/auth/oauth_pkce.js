import { kv } from '../store.js';
import { loadSdk } from '../sdk.js';

// Strategy: OAuth 2.0 authorization code with PKCE as a public client
// (Sign in with ChatGPT). Protocol mechanics come from oauth4webapi and jose;
// this file adds the Sign in with ChatGPT authorize parameters and the
// dynamic client registration handling.

export const REQUIRED_SCOPE = 'chatgpt.tokens.use.direct';
const SCOPES = `openid profile email offline_access resource.invoke ${REQUIRED_SCOPE}`;
const DYNAMIC_CLIENT_ID = 'dynamic_agent_client';
const REFRESH_MARGIN_MS = 60_000;
const PENDING_KEY = 'rumoca-assistant-oauth-pending';

const KEYS = {
    tokens: 'oauth:openai:tokens',
    clientId: 'oauth:openai:client_id',
    hostId: 'oauth:openai:host_id',
    notice: 'oauth:openai:first_sign_in_notice',
    // Revocation generation contains no secret and is deliberately outside
    // the forgotten prefix; stale tabs must not mistake deletion for generation zero.
    generation: 'auth-generation:openai',
};

export function createOAuthPkceStrategy({
    config,
    signIn,
    fetchImpl = (...args) => globalThis.fetch(...args),
    now = () => Date.now(),
    pendingStorage = globalThis.sessionStorage,
    store = kv,
    sdkLoader = loadSdk,
    locks = globalThis.navigator?.locks,
}) {
    const resource = config.openaiApiBase;
    let refreshInFlight = null;

    const authorizationServer = {
        issuer: config.openaiIssuer,
        authorization_endpoint: config.openaiAuthorizeUrl,
        token_endpoint: config.openaiTokenUrl,
    };

    // oauth4webapi refuses plain-http endpoints unless allowed; only a local
    // test authorization server is ever http.
    async function requestOptions(extra = {}) {
        const { oauth } = await sdkLoader();
        const options = { ...extra, [oauth.customFetch]: fetchImpl };
        if (config.openaiTokenUrl.startsWith('http:')) {
            options[oauth.allowInsecureRequests] = true;
        }
        return options;
    }

    async function activeClientId() {
        if (signIn.mode === 'hosted') return signIn.clientId;
        return (await store.get(KEYS.clientId)) || DYNAMIC_CLIENT_ID;
    }

    async function beginIdentity() {
        return store.atomic([KEYS.generation, KEYS.hostId, KEYS.clientId], (values) => {
            const host = values.get(KEYS.hostId) || `urn:uuid:${crypto.randomUUID()}`;
            return {
                set: [[KEYS.hostId, host]],
                result: {
                    host,
                    generation: values.get(KEYS.generation),
                    clientId: signIn.mode === 'hosted' ? signIn.clientId : values.get(KEYS.clientId) || DYNAMIC_CLIENT_ID,
                },
            };
        });
    }

    async function begin() {
        const { oauth } = await sdkLoader();
        const verifier = oauth.generateRandomCodeVerifier();
        const identity = await beginIdentity();
        const attempt = {
            verifier,
            state: oauth.generateRandomState(),
            nonce: oauth.generateRandomNonce(),
            redirectUri: signIn.redirectUri,
            clientId: identity.clientId,
            generation: identity.generation,
        };
        const url = new URL(config.openaiAuthorizeUrl);
        const params = {
            response_type: 'code',
            client_id: attempt.clientId,
            ext_agent_host_id: identity.host,
            redirect_uri: attempt.redirectUri,
            scope: SCOPES,
            resource,
            state: attempt.state,
            nonce: attempt.nonce,
            code_challenge_method: 'S256',
            code_challenge: await oauth.calculatePKCECodeChallenge(verifier),
        };
        if (attempt.clientId === DYNAMIC_CLIENT_ID) {
            params.agent_name_hint = config.agentName;
        }
        for (const [name, value] of Object.entries(params)) {
            url.searchParams.set(name, value);
        }
        if ((await store.get(KEYS.generation)) !== attempt.generation) {
            throw new Error('Sign-in was cancelled.');
        }
        pendingStorage.setItem(PENDING_KEY, JSON.stringify(attempt));
        return url.toString();
    }

    // A response while an attempt is pending must carry that attempt's state.
    function takePending(state) {
        const raw = pendingStorage.getItem(PENDING_KEY);
        if (!raw) return null;
        pendingStorage.removeItem(PENDING_KEY);
        const attempt = JSON.parse(raw);
        if (attempt.state !== state) {
            throw new Error('The sign-in response did not match this attempt (state mismatch). Try again.');
        }
        return attempt;
    }

    async function verifyIdToken(idToken, clientId, nonce) {
        const { createLocalJWKSet, jwtVerify } = await sdkLoader();
        const discovery = await fetchImpl(
            `${config.openaiIssuer}/.well-known/openid-configuration`,
        );
        if (!discovery.ok) throw new Error(`OpenID discovery failed (${discovery.status}).`);
        const { jwks_uri: jwksUri } = await discovery.json();
        const jwksResponse = await fetchImpl(jwksUri);
        if (!jwksResponse.ok) throw new Error(`Signing key download failed (${jwksResponse.status}).`);
        const { payload } = await jwtVerify(idToken, createLocalJWKSet(await jwksResponse.json()), {
            issuer: config.openaiIssuer,
            audience: clientId,
        });
        if (payload.nonce !== nonce) throw new Error('The ID token nonce does not match this sign-in attempt.');
        return payload;
    }

    function grantedScopes(tokens) {
        return String(tokens.scope || '').split(/\s+/u).filter(Boolean);
    }

    function toRecord(tokens, previous = {}) {
        const scope = grantedScopes(tokens);
        if (!scope.includes(REQUIRED_SCOPE)) {
            throw new Error(`ChatGPT did not grant ${REQUIRED_SCOPE}; the plan cannot be used here.`);
        }
        return {
            accessToken: tokens.access_token,
            refreshToken: tokens.refresh_token ?? previous.refreshToken,
            expiresAt: now() + Number(tokens.expires_in) * 1000,
            scope,
            sub: previous.sub,
        };
    }

    // Finishes a sign-in when the page was opened by the authorization
    // redirect. Returns null for an ordinary page load.
    async function completeFromUrl(urlString) {
        const url = new URL(urlString);
        const state = url.searchParams.get('state');
        if (!state) return null;
        const attempt = takePending(state);
        if (!attempt) return null;
        const { oauth } = await sdkLoader();
        if (url.searchParams.has('error')) {
            throw new Error(
                `Sign-in was not completed: ${url.searchParams.get('error_description') || url.searchParams.get('error')}`,
            );
        }
        const issuedClientId = url.searchParams.get('client_id');
        const clientId = attempt.clientId === DYNAMIC_CLIENT_ID ? issuedClientId : attempt.clientId;
        if (!clientId) throw new Error('The authorization server did not issue a client id.');
        const client = { client_id: clientId };
        const params = oauth.validateAuthResponse(
            { ...authorizationServer, authorization_response_iss_parameter_supported: false },
            client,
            url,
            attempt.state,
        );
        const response = await oauth.authorizationCodeGrantRequest(
            authorizationServer,
            client,
            oauth.None(),
            params,
            attempt.redirectUri,
            attempt.verifier,
            await requestOptions({ additionalParameters: { resource } }),
        );
        const tokens = await oauth.processAuthorizationCodeResponse(
            authorizationServer,
            client,
            response,
            { expectedNonce: attempt.nonce, requireIdToken: true },
        );
        const claims = await verifyIdToken(tokens.id_token, clientId, attempt.nonce);
        const record = { ...toRecord(tokens), sub: claims.sub };
        const committed = await store.atomic([KEYS.generation, KEYS.notice], (values) => {
            if (values.get(KEYS.generation) !== (attempt.generation ?? null)) return { result: null };
            const set = [[KEYS.tokens, record]];
            if (attempt.clientId === DYNAMIC_CLIENT_ID) set.push([KEYS.clientId, clientId]);
            return { set, result: { sub: claims.sub, firstSignIn: values.get(KEYS.notice) === null } };
        });
        if (!committed) throw new Error('Sign-in was cancelled.');
        return committed;
    }

    async function refresh(record, generation) {
        const { oauth } = await sdkLoader();
        const client = { client_id: await activeClientId() };
        const response = await oauth.refreshTokenGrantRequest(
            authorizationServer,
            client,
            oauth.None(),
            record.refreshToken,
            await requestOptions({ additionalParameters: { resource } }),
        );
        let tokens;
        try {
            tokens = await oauth.processRefreshTokenResponse(authorizationServer, client, response);
        } catch (error) {
            const current = await replaceCurrentToken(record, generation, null);
            if (current) return current;
            throw new Error(`Your ChatGPT session expired; sign in again. (${error.message})`);
        }
        // Access token, expiry, scopes and the rotated refresh token replace
        // the stored record together.
        const next = toRecord(tokens, record);
        const current = await replaceCurrentToken(record, generation, next);
        if (!current) throw new Error('ChatGPT sign-in was removed while refreshing.');
        return current;
    }

    async function replaceCurrentToken(record, generation, next) {
        return store.atomic([KEYS.generation, KEYS.tokens], (values) => {
            if (values.get(KEYS.generation) !== generation) return { result: null };
            const current = values.get(KEYS.tokens);
            if (!current) return { result: null };
            if (current.refreshToken !== record.refreshToken || current.accessToken !== record.accessToken || current.expiresAt !== record.expiresAt) {
                return { result: current };
            }
            return next
                ? { set: [[KEYS.tokens, next]], result: next }
                : { delete: [KEYS.tokens], result: null };
        });
    }

    // The stored record is read inside the single-flight so a caller that
    // arrives after a rotation never refreshes with the spent refresh token.
    async function currentRecord() {
        const { record, generation } = await store.atomic([KEYS.tokens, KEYS.generation], (values) => ({
            result: { record: values.get(KEYS.tokens), generation: values.get(KEYS.generation) },
        }));
        if (!record) throw new Error('Not signed in to ChatGPT.');
        const current = record.expiresAt - now() > REFRESH_MARGIN_MS ? record : await refresh(record, generation);
        if ((await store.get(KEYS.generation)) !== generation) throw new Error('ChatGPT sign-in was removed.');
        return current;
    }

    async function getAccessToken() {
        // A browser-wide lock prevents duplicate rotation in parallel tabs.
        // The conditional token transaction remains the authority where locks
        // are unavailable (and prevents resurrection after Forget in all cases).
        refreshInFlight ??= (locks
            ? locks.request('rumoca-assistant-openai-refresh', currentRecord)
            : currentRecord()).finally(() => {
            refreshInFlight = null;
        });
        return (await refreshInFlight).accessToken;
    }

    return {
        kind: 'oauth_pkce',
        signIn,
        load: () => store.get(KEYS.tokens),
        begin,
        completeFromUrl,
        getAccessToken,
        markNoticeShown: () => store.set(KEYS.notice, true),
        async signOut() {
            pendingStorage?.removeItem(PENDING_KEY);
            await store.atomic([], () => ({
                set: [[KEYS.generation, crypto.randomUUID()]],
                delete: [KEYS.tokens],
            }));
        },
        async forget() {
            pendingStorage?.removeItem(PENDING_KEY);
            await store.atomic([], () => ({
                set: [[KEYS.generation, crypto.randomUUID()]],
                deletePrefix: 'oauth:openai:',
            }));
        },
    };
}
