// Builds the species records the site renders from, out of rows read from the
// public_site views. No database and no files here, so it can be unit tested
// (test/records.test.mjs). export-data.mjs does the reading and writing.
//
// Name aliases (src/data/name-aliases.json) are applied here: sources disagree
// on what to call some plants, so a page can take records filed under another
// name, and two names for one plant become one page.

import { classifyTexture, normalizeTexture } from '../../src/lib/texture.js';
import { slugify, parseNativeStatusNA } from '../../src/lib/names.js';

const num = (v) => (v === null || v === undefined ? null : Number(v));

// "aronia melanocarpa" -> "Aronia melanocarpa"
export function nameFromKey(key) {
  return key ? key[0].toUpperCase() + key.slice(1) : key;
}

// Checks name-aliases.json and turns it into lookup maps.
export function readAliases(file = {}) {
  const merge = new Map(Object.entries(file.merge || {}));
  const statesFrom = new Map(Object.entries(file.states_from || {}));
  const aliasesOf = new Map();
  const isKey = (k) => typeof k === 'string' && /^[a-z][a-z-]* [a-z][a-z-]*$/.test(k);
  for (const [alias, page] of merge) {
    if (!isKey(alias) || !isKey(page)) throw new Error(`name-aliases.json: "${alias}" and "${page}" must be lowercase genus + epithet`);
    if (alias === page) throw new Error(`name-aliases.json: "${alias}" is merged into itself`);
    if (merge.has(page)) throw new Error(`name-aliases.json: "${page}" is both a page name and another name for "${merge.get(page)}"`);
    if (!aliasesOf.has(page)) aliasesOf.set(page, []);
    aliasesOf.get(page).push(alias);
  }
  for (const [page, sources] of statesFrom) {
    if (!isKey(page) || !Array.isArray(sources) || !sources.length || !sources.every(isKey)) {
      throw new Error(`name-aliases.json: states_from "${page}" must list lowercase genus + epithet names`);
    }
    if (merge.has(page)) throw new Error(`name-aliases.json: "${page}" is merged into "${merge.get(page)}", so it has no page to borrow state records for`);
    if (sources.includes(page)) throw new Error(`name-aliases.json: "${page}" borrows state records from itself`);
  }
  return { merge, aliasesOf, statesFrom };
}

// Which species get a page, and which names to read rows for.
export function planKeys(keys, aliases) {
  const pageKeys = new Set();
  for (const k of keys) pageKeys.add(aliases.merge.get(k) || k);
  const lookupKeys = new Set(pageKeys);
  for (const k of pageKeys) {
    for (const a of aliases.aliasesOf.get(k) || []) lookupKeys.add(a);
    for (const s of aliases.statesFrom.get(k) || []) lookupKeys.add(s);
  }
  return { pageKeys: [...pageKeys], lookupKeys: [...lookupKeys] };
}

const STATUS_RANK = { native: 3, both: 2, introduced: 1 };

// State status for one page from the rows of every name it draws on.
// Native beats both beats introduced, as in public_site.species_state_status.
// rows: [{ state_code, status, source, from }]
export function combineStates(rows, pageKey, nativeStatusNA) {
  let used = rows;
  // USDA-traits rows are worked out from the USDA summary string, which only
  // names Alaska and Hawaii as states. For a plant the string also puts in the
  // lower 48 they would read as "native to 1 state", so leave the map empty.
  const onlyTraits = used.length > 0 && used.every((x) => x.source === 'USDA-traits');
  if (onlyTraits && /\bL48\b/.test(nativeStatusNA || '')) used = [];

  const states = {};
  for (const x of used) {
    const have = states[x.state_code];
    if (!have || (STATUS_RANK[x.status] || 0) > (STATUS_RANK[have] || 0)) states[x.state_code] = x.status;
  }
  const sources = new Set(used.map((x) => x.source).filter(Boolean));
  const filedUnder = [...new Set(used.filter((x) => x.from !== pageKey && x.source === 'BONAP').map((x) => x.from))];
  return {
    states,
    state_source: sources.size === 0 ? null : sources.size === 1 ? [...sources][0] : 'mixed',
    states_as: filedUnder.map(nameFromKey),
  };
}

function soilSummary(s) {
  if (!s) return null;
  // p10/p90 once there are enough values for a range; lo/hi are the
  // readings themselves before that (one or two samples)
  const metric = (n, p10, p50, p90, lo, hi) =>
    num(p50) === null ? null : { n, p10: num(p10), p50: num(p50), p90: num(p90), lo: num(lo), hi: num(hi) };
  let texture = null;
  if (num(s.sand_p50) !== null) {
    const norm = normalizeTexture(num(s.sand_p50), num(s.silt_p50), num(s.clay_p50));
    texture = norm && {
      n: s.texture_n,
      ...norm,
      class: classifyTexture(norm.sand, norm.silt, norm.clay) || s.texture_class_mode || null,
    };
  }
  const nut = (n, v) => (num(v) === null ? null : { n, p50: num(v) });
  return {
    sample_count: s.sample_count,
    contributor_count: s.contributor_count,
    meets_threshold: s.meets_threshold,
    ph: metric(s.ph_n, s.ph_p10, s.ph_p50, s.ph_p90, s.ph_lo, s.ph_hi),
    organic_matter: metric(s.om_n, s.om_p10, s.om_p50, s.om_p90, s.om_lo, s.om_hi),
    texture,
    nutrients: {
      phosphorus: nut(s.p_n, s.p_p50),
      potassium: nut(s.k_n, s.k_p50),
      calcium: nut(s.ca_n, s.ca_p50),
      magnesium: nut(s.mg_n, s.mg_p50),
    },
  };
}

// The page's own reference row first; anything it leaves empty is filled from
// the rows of its other names.
function coalesceRef(rows) {
  if (!rows.length) return null;
  const out = { ...rows[0] };
  for (const r of rows.slice(1)) {
    for (const [k, v] of Object.entries(r)) {
      if ((out[k] === null || out[k] === undefined || out[k] === '') && v !== null && v !== undefined && v !== '') out[k] = v;
    }
  }
  return out;
}

// pageKeys: species that get a page (from planKeys). The row arrays come from
// the public_site views and may include rows for the other names of a page.
// Returns { records, warnings }.
export function buildRecords({ pageKeys, aliases = readAliases(), ref = [], states = [], invasive = [], soil = [], wildSp = [], wildGenus = [], photos = [] }) {
  const group = (rows) => {
    const m = new Map();
    for (const r of rows) {
      if (!m.has(r.species_key)) m.set(r.species_key, []);
      m.get(r.species_key).push(r);
    }
    return m;
  };
  const refBy = new Map(ref.map((r) => [r.species_key, r]));
  const soilBy = new Map(soil.map((r) => [r.species_key, r]));
  const wildBy = new Map(wildSp.map((r) => [r.species_key, r]));
  const genusBy = new Map(wildGenus.map((r) => [r.genus_key, r]));
  const photoBy = new Map(photos.map((r) => [r.species_key, r]));
  const statesBy = group(states);
  const invBy = group(invasive);
  const warnings = [];

  // Soil summaries are percentiles and cannot be added together here. When two
  // names for one plant both have samples, the second name keeps its own page
  // (its redirect in netlify.toml does not shadow a page that exists).
  const split = new Set();
  for (const key of pageKeys) {
    const withSoil = [key, ...(aliases.aliasesOf.get(key) || [])].filter((k) => soilBy.has(k));
    for (const k of withSoil.slice(1)) {
      split.add(k);
      warnings.push(
        `"${k}" and "${withSoil[0]}" are names for one plant and both have soil samples, so "${k}" keeps a separate page. Move the samples to one name to merge them.`
      );
    }
  }

  const records = [];
  const usedSlugs = new Set();

  for (const key of [...pageKeys, ...split]) {
    const others = split.has(key) ? [] : (aliases.aliasesOf.get(key) || []).filter((a) => !split.has(a));
    const names = [key, ...others];
    const r = coalesceRef(names.map((k) => refBy.get(k)).filter(Boolean));
    const s = names.map((k) => soilBy.get(k)).find(Boolean);
    const name = refBy.get(key)?.scientific_name || soilBy.get(key)?.species_name || (r || s ? nameFromKey(key) : null);
    if (!name) continue; // featured slug with no data at all

    let slug = slugify(name);
    if (usedSlugs.has(slug)) slug = `${slug}-${slugify(r?.usda_symbol || String(records.length))}`;
    usedSlugs.add(slug);

    const borrowed = split.has(key) ? [] : aliases.statesFrom.get(key) || [];
    const stateRows = [...names, ...borrowed].flatMap((k) => (statesBy.get(k) || []).map((x) => ({ ...x, from: k })));
    const st = combineStates(stateRows, key, r?.native_status_na);
    const anyNative = Object.values(st.states).some((v) => v === 'native' || v === 'both');
    const na = parseNativeStatusNA(r?.native_status_na);

    // wildlife: species row first; natives fall back to their genus
    const genus = name.split(' ')[0];
    let wildlife = null;
    const wOwn = wildBy.get(key);
    const w = wOwn || others.map((k) => wildBy.get(k)).find(Boolean);
    const isNativeHere = anyNative || na?.status === 'native' || na?.status === 'both';
    const wg = !w && isNativeHere ? genusBy.get(genus.toLowerCase()) : null;
    const src = w || wg;
    if (src) {
      wildlife = {
        level: w ? 'species' : 'genus',
        // a row filed under another name keeps the page's own genus
        genus: w && w !== wOwn ? genus : src.genus || genus,
        lepidoptera: num(src.lepidoptera_species_count) ?? 0,
        specialist_bees: num(src.specialist_bee_species_count) ?? 0,
        songbird_value: src.songbird_value || null,
        bird_food: src.bird_food || null,
        hummingbird: !!src.hummingbird_plant,
        keystone: !!src.is_keystone_genus,
      };
    }

    const seen = new Set();
    const listings = names
      .flatMap((k) => invBy.get(k) || [])
      .filter((x) => {
        const id = `${x.state_code}|${x.designation}|${x.source}`;
        if (seen.has(id)) return false;
        seen.add(id);
        return true;
      });
    const p = names.map((k) => photoBy.get(k)).find(Boolean);

    records.push({
      key,
      slug,
      scientific_name: name,
      ...(others.length ? { synonyms: others.map(nameFromKey) } : {}),
      genus,
      family: r?.family || null,
      common_name: r?.common_name || null,
      usda_symbol: r?.usda_symbol || null,
      usda: r
        ? {
            growth_habit: r.growth_habit,
            duration: r.duration,
            native_status_na: na?.label || null,
            na_status: na?.status || null,
            ph_min: num(r.soil_ph_min),
            ph_max: num(r.soil_ph_max),
            moisture_use: r.moisture_use,
            shade_tolerance: r.shade_tolerance,
            drought_tolerance: r.drought_tolerance,
            salinity_tolerance: r.salinity_tolerance,
            bloom_period: r.bloom_period,
          }
        : null,
      states: st.states,
      state_source: st.state_source,
      ...(st.states_as.length ? { states_as: st.states_as } : {}),
      invasive: listings.map((x) => ({
        state: x.state_code,
        designation: x.designation,
        source: x.source,
        url: x.source_url,
      })),
      soil: soilSummary(s),
      wildlife,
      photo: p
        ? {
            src: p.image_url,
            large: p.large_url || p.image_url,
            w: p.width || null,
            h: p.height || null,
            source: p.source,
            license: p.license,
            creator: p.creator,
            page: p.page_url,
          }
        : null,
    });
  }

  records.sort((a, b) => a.scientific_name.localeCompare(b.scientific_name));
  return { records, warnings };
}
