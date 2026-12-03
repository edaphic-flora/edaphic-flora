// The /admin/ API (functions/admin.mjs): who may use it, what it accepts,
// and the admin_api database calls.
//
// An admin is a verified Firebase sign-in (lib/auth.mjs) whose email is in the
// ADMIN_EMAILS Netlify variable: comma-separated, any case, spaces ignored,
// as in the Shiny app. The database checks the email again against its own
// list (site_admins in sql/admin.sql), so this list alone is not enough.

import { getStore } from '@netlify/blobs';
import { verifyFirebaseToken, AuthError } from './auth.mjs';
import { withClient, json } from './db.mjs';

// The weekly backup files (lib/backup.mjs imports this module, so the store
// name and file pattern are repeated here)
const BACKUP_STORE = 'backups';
const BACKUP_KEY_RE = /^backup-(\d{4}-\d{2}-\d{2})\.json$/;
// How long the Netlify build hook gets to answer
const HOOK_TIMEOUT_MS = 10_000;

export function adminEmails(value) {
  return new Set(
    String(value ?? '')
      .split(',')
      .map((s) => s.trim().toLowerCase())
      .filter(Boolean)
  );
}

export function isAdminEmail(email, value) {
  if (typeof email !== 'string' || !email.trim()) return false;
  return adminEmails(value).has(email.trim().toLowerCase());
}

export const MAX_REASON = 500;
export const MAX_SEARCH = 100;
// Contributor ids are Polished ids (from the app) or Firebase uids
const USER_ID_RE = /^[\x21-\x7e]{1,128}$/;

export class InputError extends Error {}

// Optional free text: trimmed string or null
export function optionalText(v, max, label) {
  if (v === undefined || v === null) return null;
  if (typeof v !== 'string') throw new InputError(`${label} must be text.`);
  const t = v.trim();
  if (t.length > max) throw new InputError(`Keep the ${label.toLowerCase()} under ${max} characters.`);
  return t || null;
}

export function userId(v) {
  if (typeof v !== 'string' || !USER_ID_RE.test(v)) throw new InputError('That contributor id does not look right.');
  return v;
}

// Positive whole number from a query string, or null when absent
export function optionalInt(v, { max = 999_999_999 } = {}) {
  if (v === null || v === undefined || v === '') return null;
  if (!/^\d{1,9}$/.test(v) || Number(v) < 1 || Number(v) > max) throw new InputError('A number in the request is out of range.');
  return Number(v);
}

// ---- the handler (functions/admin.mjs exports it)

const MAX_BODY = 4096;
const ORIGIN_OK = /^(https:\/\/(www\.)?edaphicflora\.org|https:\/\/([a-z0-9-]+--)?edaphicflora\.netlify\.app|http:\/\/localhost:(8888|4321))$/;
const SAMPLE_ACTION = /^\/api\/admin\/samples\/(\d{1,9})\/(flag|unflag)$/;

// Netlify build hook URLs only: the admin function never posts anywhere else
const BUILD_HOOK_RE = /^https:\/\/api\.netlify\.com\/build_hooks\/[A-Za-z0-9]+$/;

const NOT_ADMIN = 'This page is for site administrators.';
const NOT_IN_DB =
  'Your email is in ADMIN_EMAILS but not in the database admin list. Add it to site_admins (see site/sql/admin.sql).';

function routeOf(method, path) {
  const m = SAMPLE_ACTION.exec(path);
  if (method === 'POST' && m) return { name: m[2], id: Number(m[1]) };
  const name = {
    'GET /api/admin/me': 'me',
    'GET /api/admin/samples': 'samples',
    'GET /api/admin/contributors': 'contributors',
    'GET /api/admin/disabled': 'disabled',
    'GET /api/admin/audit': 'audit',
    'GET /api/admin/new': 'new_since',
    'GET /api/admin/backup': 'backup',
    'POST /api/admin/rebuild': 'rebuild',
    'POST /api/admin/users/flag': 'flag_user',
    'POST /api/admin/users/disable': 'disable',
    'POST /api/admin/users/enable': 'enable',
  }[`${method} ${path}`];
  return name ? { name } : null;
}

const num = (v) => (v == null ? null : Number(v));

/**
 * @param {object} [deps] for tests
 * @param {(req: Request) => Promise<{uid: string, email: string}>} [deps.verify]
 * @param {(url: string, fn: Function) => Promise<any>} [deps.connect]
 * @param {Record<string, string|undefined>} [deps.env]
 * @param {typeof fetch} [deps.fetchImpl] used only to call the Netlify build hook
 * @param {() => {list: Function}} [deps.backups] the Netlify Blobs store holding the weekly backups
 */
export function createAdminHandler({
  verify = (req) => verifyFirebaseToken(req, { projectId: process.env.PUBLIC_FIREBASE_PROJECT_ID }),
  connect = withClient,
  env = process.env,
  fetchImpl = globalThis.fetch,
  backups = () => getStore(BACKUP_STORE),
} = {}) {
  return async (req) => {
    const origin = req.headers.get('origin');
    if (origin && !ORIGIN_OK.test(origin)) return json({ error: 'Forbidden' }, 403);

    const url = new URL(req.url);
    const route = routeOf(req.method, url.pathname.replace(/\/+$/, ''));
    if (!route) return json({ error: 'Not found' }, 404);

    // 1. A verified sign-in
    let who;
    try {
      who = await verify(req);
    } catch (e) {
      if (e instanceof AuthError) return json({ error: e.message, code: e.code }, e.status);
      console.error('admin auth failed:', e.message);
      return json({ error: 'Sign-in could not be checked. Please try again.' }, 503);
    }
    // 2. An admin email, checked here before anything touches the database
    if (!isAdminEmail(who.email, env.ADMIN_EMAILS)) return json({ error: NOT_ADMIN, code: 'not_admin' }, 403);
    if (!env.SITE_ADMIN_DATABASE_URL) {
      return json({ error: 'Admin tools are not set up on this copy of the site yet.', code: 'not_configured' }, 503);
    }

    // 3. The request itself
    let args;
    try {
      args = await readArgs(req, route, url.searchParams);
    } catch (e) {
      if (e instanceof InputError) return json({ error: e.message }, e.status || 400);
      throw e;
    }

    // A rebuild needs the build hook; say so before logging a request for one
    if (route.name === 'rebuild' && !BUILD_HOOK_RE.test(env.NETLIFY_BUILD_HOOK || '')) {
      return json({ error: 'Rebuilds are not set up yet: add NETLIFY_BUILD_HOOK in Netlify.', code: 'not_configured' }, 503);
    }

    try {
      return await connect(env.SITE_ADMIN_DATABASE_URL, (c) =>
        run(c, route.name, [who.uid, who.email], args, who, { hook: env.NETLIFY_BUILD_HOOK, fetchImpl, backups })
      );
    } catch (e) {
      if (e.code === '42501' && /not a site admin/.test(e.message || '')) {
        return json({ error: NOT_IN_DB, code: 'not_admin_db' }, 403);
      }
      console.error('admin api error:', e.code || '', e.message);
      return json({ error: 'Something went wrong on our end. Please try again in a minute.' }, 500);
    }
  };
}

async function readArgs(req, route, qs) {
  if (req.method === 'GET') {
    if (route.name === 'samples') {
      return {
        flagged: qs.get('flagged') === '1' || qs.get('flagged') === 'true',
        user: qs.get('user') ? userId(qs.get('user').trim()) : null,
        q: optionalText(qs.get('q'), MAX_SEARCH, 'Search'),
        before: optionalInt(qs.get('before')),
        limit: optionalInt(qs.get('limit'), { max: 200 }) ?? 50,
      };
    }
    if (route.name === 'audit') {
      const action = optionalText(qs.get('action'), 50, 'Action');
      if (action && !/^[a-z_]{1,50}$/.test(action)) throw new InputError('Unknown action.');
      return {
        action,
        q: optionalText(qs.get('q'), MAX_SEARCH, 'Search'),
        before: optionalInt(qs.get('before')),
        limit: optionalInt(qs.get('limit'), { max: 500 }) ?? 100,
      };
    }
    if (route.name === 'new_since') return { after: optionalInt(qs.get('after')) ?? 0 };
    return {};
  }

  // POST: unflag and rebuild need no body; the rest send small JSON objects
  if (route.name === 'unflag') return { id: route.id };
  if (route.name === 'rebuild') return {};
  if (!(req.headers.get('content-type') || '').includes('application/json')) {
    throw Object.assign(new InputError('Send JSON.'), { status: 415 });
  }
  const text = await req.text();
  if (text.length > MAX_BODY) throw Object.assign(new InputError('That request is too large.'), { status: 413 });
  let body;
  try {
    body = JSON.parse(text);
  } catch {
    throw new InputError('The request was not understood.');
  }
  if (!body || typeof body !== 'object' || Array.isArray(body)) throw new InputError('The request was not understood.');

  const reason = optionalText(body.reason, MAX_REASON, 'Reason');
  if (route.name === 'flag') return { id: route.id, reason };
  const user = userId(body.user_id);
  if (route.name === 'enable') return { user };
  if (route.name === 'flag_user') return { user, reason };
  if (body.flag_samples !== undefined && typeof body.flag_samples !== 'boolean') {
    throw new InputError('flag_samples must be true or false.');
  }
  return { user, reason, flagSamples: body.flag_samples === true }; // disable
}

// The date of the newest weekly backup file in the store: "2026-11-30", null
// when there is none, undefined when the store could not be read.
async function newestBackupFile(backups) {
  try {
    const { blobs } = await backups().list();
    const dates = blobs.map((b) => BACKUP_KEY_RE.exec(b.key)?.[1]).filter(Boolean).sort();
    return dates.length ? dates[dates.length - 1] : null;
  } catch (e) {
    console.error('backup store not readable:', String(e?.message || '').slice(0, 120));
    return undefined;
  }
}

async function run(c, name, admin, a, who, { hook, fetchImpl, backups } = {}) {
  const one = async (sql, params) => (await c.query(sql, [...admin, ...params])).rows[0].r;

  switch (name) {
    case 'new_since': {
      const r = await one('SELECT admin_api.new_since($1, $2, $3) AS r', [a.after]);
      // last_backup (from the audit log) says an export ran; this says a file was saved
      return json({ ...r, last_backup_file: await newestBackupFile(backups) });
    }

    case 'rebuild': {
      // The database checks the admin, enforces the limits and logs the
      // request. All in one transaction, kept only if Netlify accepts the
      // build: a failed call does not use up one of the month's rebuilds.
      await c.query('BEGIN');
      try {
        const r = await one('SELECT admin_api.request_rebuild($1, $2) AS r', []);
        if (r.status === 'too_soon' || r.status === 'monthly_limit') {
          await c.query('ROLLBACK');
          return r.status === 'too_soon'
            ? json({ error: `The site was rebuilt less than an hour ago. Try again in ${r.minutes} minutes.`, code: 'too_soon' }, 429)
            : json({ error: `That is ${r.limit} rebuilds in 30 days, the limit that keeps the site inside its Netlify credits.`, code: 'monthly_limit' }, 429);
        }
        let res;
        try {
          res = await fetchImpl(hook, { method: 'POST', body: '{}', signal: AbortSignal.timeout(HOOK_TIMEOUT_MS) });
        } catch {
          res = null;
        }
        if (!res || !res.ok) {
          await c.query('ROLLBACK');
          console.error('build hook failed:', res ? res.status : 'no response');
          return json({ error: 'Netlify did not accept the rebuild request, so it was not counted. Check the build hook.' }, 502);
        }
        await c.query('COMMIT');
        return json({ left: r.left });
      } catch (e) {
        await c.query('ROLLBACK').catch(() => {});
        throw e;
      }
    }

    case 'backup': {
      const r = await one('SELECT admin_api.backup_export($1, $2, $3) AS r', ['admin page download']);
      const day = new Date().toISOString().slice(0, 10);
      return json(r, 200, { 'Content-Disposition': `attachment; filename="edaphic-flora-backup-${day}.json"` });
    }

    case 'me': {
      const r = await one('SELECT admin_api.whoami($1, $2) AS r', []);
      return json({ email: who.email, ...r });
    }

    case 'samples': {
      const { rows } = await c.query('SELECT * FROM admin_api.samples($1, $2, $3, $4, $5, $6, $7)', [
        ...admin, a.flagged, a.user, a.q, a.before, a.limit,
      ]);
      return json({
        samples: rows.map((r) => ({
          id: r.id,
          species: r.species,
          cultivar: r.cultivar,
          user_id: r.created_by,
          ph: num(r.ph),
          organic_matter: num(r.organic_matter),
          texture_class: r.texture_class,
          outcome: r.outcome,
          ecoregion: r.ecoregion_l4,
          notes: r.notes,
          inat_url: r.inat_url,
          date: r.sample_date,
          added: r.created_at,
          flagged: r.flagged,
          flag_reason: r.flag_reason,
          user_disabled: r.user_disabled,
        })),
        next: rows.length === a.limit ? rows[rows.length - 1].id : null,
      });
    }

    case 'flag':
    case 'unflag': {
      const r = name === 'flag'
        ? await one('SELECT admin_api.flag_sample($1, $2, $3, $4) AS r', [a.id, a.reason])
        : await one('SELECT admin_api.unflag_sample($1, $2, $3) AS r', [a.id]);
      if (r.status === 'ok') return json({ changed: r.changed });
      if (r.status === 'not_found') return json({ error: 'That sample was not found.' }, 404);
      return json({ error: r.error || 'That was not allowed.' }, 400);
    }

    case 'contributors': {
      const { rows } = await c.query('SELECT * FROM admin_api.contributors($1, $2, $3)', [...admin, 2000]);
      return json({ contributors: rows });
    }

    case 'disabled': {
      const { rows } = await c.query('SELECT * FROM admin_api.disabled_accounts($1, $2)', admin);
      return json({ disabled: rows });
    }

    case 'flag_user':
    case 'disable': {
      const r = name === 'flag_user'
        ? await one('SELECT admin_api.flag_user_samples($1, $2, $3, $4) AS r', [a.user, a.reason])
        : await one('SELECT admin_api.disable_user($1, $2, $3, $4, $5) AS r', [a.user, a.reason, a.flagSamples]);
      if (r.status === 'ok') return json({ flagged: r.flagged });
      if (r.status === 'unknown_user') return json({ error: 'No contributor has that id.' }, 404);
      return json({ error: r.error || 'That was not allowed.' }, 400);
    }

    case 'enable': {
      const r = await one('SELECT admin_api.enable_user($1, $2, $3) AS r', [a.user]);
      if (r.status === 'ok') return json({});
      return json({ error: 'That account is not disabled.' }, 404);
    }

    case 'audit': {
      const { rows } = await c.query('SELECT * FROM admin_api.audit_entries($1, $2, $3, $4, $5, $6)', [
        ...admin, a.action, a.q, a.before, a.limit,
      ]);
      return json({ entries: rows, next: rows.length === a.limit ? rows[rows.length - 1].id : null });
    }

    default:
      return json({ error: 'Not found' }, 404);
  }
}

