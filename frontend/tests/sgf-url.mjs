// Run with: node tests/sgf-url.mjs
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { runInNewContext } from 'node:vm';

const html = readFileSync(new URL('../public/index.html', import.meta.url), 'utf8');
const script = html.slice(html.indexOf('const sgfSource ='), html.indexOf('async function loadSgf'));

async function load({ saved = null, ok = true, search = '?sgf=%2Fgame.sgf' } = {}) {
    const loaded = [], errors = [], requests = [];
    runInNewContext(script, {
        URLSearchParams, saved, location: { search },
        app: { ports: {
            sgfLoaded: { send: text => loaded.push(text) },
            sgfLoadFailed: { send: text => errors.push(text) },
        } },
        fetch: async url => {
            requests.push(url);
            return { ok, status: 404, text: async () => '(;SZ[9])' };
        },
    });
    await new Promise(resolve => setImmediate(resolve));
    return { loaded, errors, requests };
}

assert.deepEqual(await load(), { loaded: ['(;SZ[9])'], errors: [], requests: ['/game.sgf'] });
assert.deepEqual((await load({ ok: false })).errors, ['Could not load SGF: HTTP 404']);
assert.deepEqual((await load({ saved: { move: 12 } })).requests, []);
assert.deepEqual((await load({ search: '' })).requests, []);
console.log('SGF URL loading tests passed');
