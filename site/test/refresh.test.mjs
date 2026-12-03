import { test } from 'node:test';
import assert from 'node:assert/strict';
import { runRefreshFallback, MAX_AGE_DAYS } from '../netlify/lib/refresh.mjs';

const HOOK = 'https://api.netlify.com/build_hooks/abc123DEF456';
const ENV = { URL: 'https://edaphicflora.org', NETLIFY_BUILD_HOOK: HOOK };
const NOW = new Date('2026-12-09T09:17:00Z'); // a Wednesday

function run({ builtAt, env = ENV, buildStatus = 200, hookStatus = 200, body } = {}) {
  const calls = [];
  const fetchImpl = async (url, init = {}) => {
    calls.push({ url, method: init.method || 'GET' });
    if (url === HOOK) {
      if (hookStatus === 'down') throw new TypeError('fetch failed');
      return new Response(null, { status: hookStatus });
    }
    if (buildStatus === 'down') throw new TypeError('fetch failed');
    return new Response(body ?? JSON.stringify({ built_at: builtAt }), { status: buildStatus });
  };
  return runRefreshFallback({ env, fetchImpl, now: NOW }).then((r) => ({ r, calls }));
}
const posts = (calls) => calls.filter((c) => c.method === 'POST');

test('a site built this week is left alone', async () => {
  const { r, calls } = await run({ builtAt: '2026-12-07T09:41:00Z' }); // Monday's run
  assert.deepEqual(r, { status: 'fresh', days: 1 });
  assert.equal(calls[0].url, 'https://edaphicflora.org/build.json');
  assert.equal(posts(calls).length, 0);
  assert.equal((await run({ builtAt: '2026-12-03T10:00:00Z' })).r.status, 'fresh'); // 5 days
});

test('a site not built for six days gets one rebuild', async () => {
  assert.equal(MAX_AGE_DAYS, 6);
  const { r, calls } = await run({ builtAt: '2026-11-30T09:41:00Z' }); // last Monday's run was the newest
  assert.deepEqual(r, { status: 'rebuilt', days: 8 });
  assert.deepEqual(posts(calls), [{ url: HOOK, method: 'POST' }]);
});

test('an unreadable build date never triggers a rebuild', async () => {
  for (const opts of [{ buildStatus: 404 }, { buildStatus: 'down' }, { body: 'not json' }, { body: '{}' }, { builtAt: 'yesterday' }]) {
    const { r, calls } = await run(opts);
    assert.equal(r.status, 'failed', JSON.stringify(opts));
    assert.equal(posts(calls).length, 0);
  }
});

test('a refused or unanswered build hook is reported as failed', async () => {
  for (const hookStatus of [404, 500, 'down']) {
    const { r } = await run({ builtAt: '2026-11-20T00:00:00Z', hookStatus });
    assert.equal(r.status, 'failed', String(hookStatus));
  }
});

test('does nothing without a real build hook or site address', async () => {
  for (const env of [{}, { URL: ENV.URL }, { ...ENV, NETLIFY_BUILD_HOOK: 'https://evil.example/build_hooks/abc' }, { NETLIFY_BUILD_HOOK: HOOK }]) {
    const { r, calls } = await run({ builtAt: '2026-01-01T00:00:00Z', env });
    assert.equal(r.status, 'skipped');
    assert.equal(calls.length, 0);
  }
});
