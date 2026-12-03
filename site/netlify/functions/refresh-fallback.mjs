// Scheduled: every Wednesday 09:17 UTC, two days after the weekly refresh that
// GitHub runs. If the live site has not been built for six days (the weekly
// run was switched off or failed), ask Netlify for a build. Otherwise it does
// nothing. Runs only on the published production site and has no URL.
// The logic and the reasons are in ../lib/refresh.mjs.

import { runRefreshFallback } from '../lib/refresh.mjs';

export default async () => {
  const r = await runRefreshFallback({ env: process.env });
  if (r.status === 'fresh') console.log(`site built ${r.days} days ago; nothing to do`);
  else if (r.status === 'rebuilt') console.log(`site built ${r.days} days ago; rebuild requested (the weekly GitHub run did not happen)`);
  else console.error(`fallback refresh ${r.status}:`, r.reason);
  return new Response(null, { status: r.status === 'failed' ? 500 : 204 });
};

export const config = { schedule: '17 9 * * 3' };
