// Fallback for the weekly refresh. The GitHub workflow
// (.github/workflows/site-weekly-rebuild.yml) rebuilds the site every Monday,
// but GitHub switches off scheduled workflows in a public repository after 60
// days without commits, and a run can fail before it reaches the rebuild.
// This checks, two days later, when the live site was last built and asks
// Netlify for a build only if that was too long ago. In a normal week it does
// nothing, so it costs no deploy credits.

export const MAX_AGE_DAYS = 6;
const BUILD_HOOK_RE = /^https:\/\/api\.netlify\.com\/build_hooks\/[A-Za-z0-9]+$/;
const DAY_MS = 86_400_000;

/**
 * @param {object} deps
 * @param {Record<string, string|undefined>} deps.env  URL (the site's address, set by Netlify) and NETLIFY_BUILD_HOOK
 * @param {typeof fetch} [deps.fetchImpl]
 * @param {Date} [deps.now]
 * @returns {Promise<{status: 'fresh'|'rebuilt'|'skipped'|'failed', days?: number, reason?: string}>}
 */
export async function runRefreshFallback({ env, fetchImpl = globalThis.fetch, now = new Date() }) {
  const hook = env.NETLIFY_BUILD_HOOK || '';
  if (!BUILD_HOOK_RE.test(hook) || !/^https:\/\//.test(env.URL || '')) {
    return { status: 'skipped', reason: 'NETLIFY_BUILD_HOOK or the site address is not set' };
  }

  // No answer or an unreadable date is not a reason to spend a deploy: only a
  // build date that is plainly old is.
  let builtAt;
  try {
    const res = await fetchImpl(`${env.URL.replace(/\/+$/, '')}/build.json`, { signal: AbortSignal.timeout(10_000) });
    if (!res.ok) return { status: 'failed', reason: `build date not readable (${res.status})` };
    builtAt = Date.parse((await res.json()).built_at);
  } catch {
    return { status: 'failed', reason: 'build date not readable' };
  }
  if (!Number.isFinite(builtAt)) return { status: 'failed', reason: 'build date not readable' };

  const days = Math.floor((now.getTime() - builtAt) / DAY_MS);
  if (days < MAX_AGE_DAYS) return { status: 'fresh', days };

  try {
    const res = await fetchImpl(hook, { method: 'POST', body: '{}', signal: AbortSignal.timeout(10_000) });
    if (!res.ok) return { status: 'failed', days, reason: `Netlify did not accept the build (${res.status})` };
  } catch {
    return { status: 'failed', days, reason: 'Netlify did not answer' };
  }
  return { status: 'rebuilt', days };
}
