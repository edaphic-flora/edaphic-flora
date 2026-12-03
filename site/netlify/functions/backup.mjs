// Scheduled: every Monday 09:17 UTC, save a backup of the contributed data to
// the private "backups" Netlify Blobs store and keep the newest eight.
// Runs only on the published production site (Netlify does not run scheduled
// functions on branch deploys). It has no URL: nobody can call it.
//
// Get a copy back with the Netlify CLI, from site/:
//   npx netlify blobs:list backups
//   npx netlify blobs:get backups backup-2026-11-16.json > backup.json
// or download a fresh one from /admin/.

import { getStore } from '@netlify/blobs';
import { withClient } from '../lib/db.mjs';
import { runBackup, STORE } from '../lib/backup.mjs';

// A run that saved nothing answers 500, so it shows as failed in Netlify's
// function log. /admin/ shows the date of the newest file actually in the store.
export default async () => {
  try {
    const r = await runBackup({ connect: withClient, store: getStore(STORE), env: process.env });
    if (r.status === 'skipped') {
      console.error('backup skipped:', r.reason);
      return new Response(null, { status: 500 });
    }
    console.log('backup saved:', r.key, JSON.stringify(r.rows), r.pruned.length ? `removed ${r.pruned.length} old` : '');
    return new Response(null, { status: 204 });
  } catch (e) {
    // No details: the error text could hold connection information
    console.error('backup failed:', e.code || '', String(e.message || '').slice(0, 120));
    return new Response(null, { status: 500 });
  }
};

export const config = { schedule: '17 9 * * 1' };
