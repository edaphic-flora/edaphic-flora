#!/usr/bin/env node
// Export public data from Neon for the static site build.
//
// Reads ONLY the public_site views (see sql/public_views.sql) and writes
// src/data/generated/species.json, which the Astro pages render from.
//
// Environment:
//   DATABASE_URL       Postgres connection string (use the read-only
//                      site_reader role). Read from site/.env when present
//                      (npm scripts pass --env-file-if-exists). If unset, the site builds from
//                      src/data/sample/species.json and shows a "sample data"
//                      ribbon.
//   SITE_SCOPE         Which species get pages:
//                        curated (default) species with soil samples or
//                                          wildlife data, plus featured ones
//                        native            curated + every species with a
//                                          native US state record and USDA traits
//                        all               curated + every species with any
//                                          US state record
//   ALLOW_SAMPLE_DATA  Set to "true" to let a production build run without
//                      DATABASE_URL. Otherwise production fails loudly so
//                      sample numbers never go live by accident.
//   EXPORT_OUT         Override output path (used to regenerate the sample file).
//   EXPORT_LABEL       "database" (default) or "sample".

import fs from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';
import pg from 'pg';
import { readAliases, planKeys, buildRecords } from './lib/records.mjs';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '..');
const OUT = process.env.EXPORT_OUT
  ? path.resolve(process.env.EXPORT_OUT)
  : path.join(root, 'src/data/generated/species.json');
const LABEL = process.env.EXPORT_LABEL || 'database';
const SCOPE = (process.env.SITE_SCOPE || 'curated').toLowerCase();
const isProduction = process.env.CONTEXT === 'production';

const log = (...a) => console.log('[export-data]', ...a);

async function main() {
  const url = process.env.DATABASE_URL;
  if (!url) {
    if (isProduction && process.env.ALLOW_SAMPLE_DATA !== 'true') {
      console.error(
        '[export-data] DATABASE_URL is not set for a production build.\n' +
          'Add it in Netlify (Site configuration > Environment variables), or set\n' +
          'ALLOW_SAMPLE_DATA=true if you really want to publish sample data.'
      );
      process.exit(1);
    }
    log('DATABASE_URL not set, so the site will build from sample data.');
    return;
  }
  if (!['curated', 'native', 'all'].includes(SCOPE)) {
    throw new Error(`SITE_SCOPE must be curated, native or all (got "${SCOPE}")`);
  }

  const curated = JSON.parse(await fs.readFile(path.join(root, 'src/data/curated.json'), 'utf8'));
  const featuredKeys = (curated.featured || []).map((s) => s.replace(/-/g, ' '));
  // Plants that sources file under different names (see scripts/lib/records.mjs)
  const aliases = readAliases(JSON.parse(await fs.readFile(path.join(root, 'src/data/name-aliases.json'), 'utf8')));

  const client = new pg.Client({
    connectionString: url,
    ssl: /sslmode=disable/.test(url) || /@(localhost|127\.0\.0\.1)|host=\/tmp/.test(url) ? false : { rejectUnauthorized: true },
    statement_timeout: 120000,
  });
  await client.connect();
  const q = async (sql, params = []) => (await client.query(sql, params)).rows;

  try {
    const [settings] = await q('SELECT * FROM public_site.settings');

    // ---- choose which species get pages
    const curatedKeys = await q(
      `SELECT species_key FROM public_site.soil_species_summary
       UNION SELECT species_key FROM public_site.wildlife_species_summary
       UNION SELECT unnest($1::text[])`,
      [featuredKeys]
    );
    const keys = new Set(curatedKeys.map((r) => r.species_key));
    if (SCOPE === 'native') {
      const rows = await q(
        `SELECT DISTINCT s.species_key FROM public_site.species_state_status s
         JOIN public_site.species_reference r USING (species_key)
         WHERE s.status IN ('native','both') AND r.growth_habit IS NOT NULL`
      );
      rows.forEach((r) => keys.add(r.species_key));
    } else if (SCOPE === 'all') {
      const rows = await q('SELECT DISTINCT species_key FROM public_site.species_state_status');
      rows.forEach((r) => keys.add(r.species_key));
    }
    // pageKeys get a page; keyList also holds the other names their records sit under
    const { pageKeys, lookupKeys: keyList } = planKeys(keys, aliases);
    log(`scope=${SCOPE}: ${pageKeys.length} species`);

    // ---- pull everything for those species (one query at a time on one connection)
    const ref = await q('SELECT * FROM public_site.species_reference WHERE species_key = ANY($1)', [keyList]);
    const states = await q('SELECT species_key, state_code, status, source FROM public_site.species_state_status WHERE species_key = ANY($1)', [keyList]);
    const invasive = await q('SELECT species_key, state_code, designation, source, source_url FROM public_site.species_invasive WHERE species_key = ANY($1)', [keyList]);
    const soil = await q('SELECT * FROM public_site.soil_species_summary WHERE species_key = ANY($1)', [keyList]);
    const wildSp = await q('SELECT * FROM public_site.wildlife_species_summary WHERE species_key = ANY($1)', [keyList]);
    const wildGenus = await q('SELECT * FROM public_site.wildlife_genus_summary');
    let photos = [];
    try {
      photos = await q('SELECT * FROM public_site.species_photos WHERE species_key = ANY($1)', [keyList]);
    } catch (err) {
      log('no photos yet (run sql/species_photos.sql, then npm run fetch-photos):', err.message.split('\n')[0]);
    }

    const { records, warnings } = buildRecords({ pageKeys, aliases, ref, states, invasive, soil, wildSp, wildGenus, photos });
    warnings.forEach((w) => log('WARNING:', w));
    const unnamed = records.filter((r) => !r.common_name && !curated.species?.[r.slug]?.common_name);
    if (unnamed.length) {
      log(`${unnamed.length} species have no common name (add one in src/data/curated.json): ${unnamed.map((r) => r.slug).join(', ')}`);
    }

    const out = {
      meta: {
        source: LABEL,
        generated_at: new Date().toISOString(),
        scope: SCOPE,
        thresholds: settings,
        species_count: records.length,
        public_sample_count: records.reduce((t, r) => t + (r.soil?.sample_count || 0), 0),
        photo_count: records.filter((r) => r.photo).length,
      },
      species: records,
    };
    await fs.mkdir(path.dirname(OUT), { recursive: true });
    await fs.writeFile(OUT, JSON.stringify(out, null, LABEL === 'sample' ? 1 : 0));
    log(`wrote ${records.length} species to ${path.relative(root, OUT)}`);
  } finally {
    await client.end();
  }
}

main().catch((err) => {
  console.error('[export-data] failed:', err.message);
  process.exit(1);
});
