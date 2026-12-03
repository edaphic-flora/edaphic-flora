// When this copy of the site was built. The fallback refresh
// (netlify/functions/refresh-fallback.mjs) reads it to tell whether the weekly
// rebuild happened.
export function GET() {
  return new Response(JSON.stringify({ built_at: new Date().toISOString() }), {
    headers: { 'Content-Type': 'application/json; charset=utf-8' },
  });
}
