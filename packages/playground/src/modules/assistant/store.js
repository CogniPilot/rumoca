// Per-device persistence for assistant connections. Everything lives in this
// browser's IndexedDB; nothing is sent to or kept by the site.

const DB_NAME = 'rumoca-assistant';
const STORE_NAME = 'kv';

let dbPromise = null;

function openDb() {
    if (dbPromise) return dbPromise;
    dbPromise = new Promise((resolve, reject) => {
        const request = indexedDB.open(DB_NAME, 1);
        request.onupgradeneeded = () => request.result.createObjectStore(STORE_NAME);
        request.onsuccess = () => resolve(request.result);
        request.onerror = () => {
            dbPromise = null;
            reject(new Error(`Browser storage is unavailable: ${request.error?.message || 'open failed'}`));
        };
    });
    return dbPromise;
}

async function run(mode, action) {
    const db = await openDb();
    return await new Promise((resolve, reject) => {
        const transaction = db.transaction(STORE_NAME, mode);
        const request = action(transaction.objectStore(STORE_NAME));
        transaction.oncomplete = () => resolve(request.result);
        transaction.onerror = () => reject(new Error(`Browser storage failed: ${transaction.error?.message}`));
    });
}

// One read-write transaction owns conditional updates and prefix deletion.
// The callback is synchronous: no network await may let the transaction close
// and then recreate a credential that was removed by another tab.
async function atomic(keys, update) {
    const db = await openDb();
    return await new Promise((resolve, reject) => {
        const transaction = db.transaction(STORE_NAME, 'readwrite');
        const store = transaction.objectStore(STORE_NAME);
        const values = new Map();
        let pending = keys.length;
        let result;
        const apply = () => {
            try {
                const change = update(values);
                result = change?.result;
                for (const [key, value] of change?.set ?? []) store.put(value, key);
                for (const key of change?.delete ?? []) store.delete(key);
                if (change?.deletePrefix) {
                    const cursor = store.openKeyCursor();
                    cursor.onsuccess = () => {
                        const entry = cursor.result;
                        if (!entry) return;
                        if (String(entry.primaryKey).startsWith(change.deletePrefix)) store.delete(entry.primaryKey);
                        entry.continue();
                    };
                }
            } catch (error) {
                transaction.abort();
                reject(error);
            }
        };
        for (const key of keys) {
            const request = store.get(key);
            request.onsuccess = () => {
                values.set(key, request.result ?? null);
                if (--pending === 0) apply();
            };
        }
        if (!pending) apply();
        transaction.oncomplete = () => resolve(result);
        transaction.onerror = () => reject(new Error(`Browser storage failed: ${transaction.error?.message}`));
        transaction.onabort = () => reject(new Error('Browser storage transaction aborted.'));
    });
}

export const kv = {
    atomic,
    get: async (key) => (await run('readonly', (store) => store.get(key))) ?? null,
    set: (key, value) => run('readwrite', (store) => store.put(value, key)),
    delete: (key) => run('readwrite', (store) => store.delete(key)),
    deletePrefix: (prefix) => atomic([], () => ({ deletePrefix: prefix })),
};
