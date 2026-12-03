import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import { readAliases, planKeys, buildRecords, combineStates, nameFromKey } from '../scripts/lib/records.mjs';
import { slugify } from '../src/lib/names.js';

const read = (p) => fs.readFileSync(new URL(p, import.meta.url), 'utf8');
const aliasFile = JSON.parse(read('../src/data/name-aliases.json'));

const refRow = (key, extra = {}) => ({ species_key: key, scientific_name: nameFromKey(key), usda_symbol: null, family: null, common_name: null, native_status_na: null, growth_habit: null, duration: null, ...extra });
const stateRow = (key, code, status = 'native', source = 'BONAP') => ({ species_key: key, state_code: code, status, source });
const soilRow = (key, n = 1) => ({ species_key: key, species_name: nameFromKey(key), sample_count: n, contributor_count: 1, meets_threshold: true, ph_n: n, ph_p50: 6.2 });
const build = (keys, file, rows) => {
  const aliases = readAliases(file);
  const { pageKeys, lookupKeys } = planKeys(keys, aliases);
  return { lookupKeys, ...buildRecords({ pageKeys, aliases, ...rows }) };
};
const bySlug = (records) => Object.fromEntries(records.map((r) => [r.slug, r]));

test('a species with no aliases comes out as before', () => {
  const { records, warnings } = build(['acer rubrum'], {}, {
    ref: [refRow('acer rubrum', { common_name: 'red maple', native_status_na: 'CAN, L48, N, Native', growth_habit: 'Tree' })],
    states: [stateRow('acer rubrum', 'CT'), stateRow('acer rubrum', 'ME')],
    invasive: [],
  });
  assert.equal(warnings.length, 0);
  assert.equal(records.length, 1);
  const r = records[0];
  assert.equal(r.slug, 'acer-rubrum');
  assert.deepEqual(r.states, { CT: 'native', ME: 'native' });
  assert.equal(r.state_source, 'BONAP');
  assert.equal(r.synonyms, undefined);
  assert.equal(r.states_as, undefined);
  assert.equal(r.usda.na_status, 'native');
});

test('two names for one plant become one page that holds the records of both', () => {
  const file = { merge: { 'photinia melanocarpa': 'aronia melanocarpa' } };
  const { records, lookupKeys } = build(['photinia melanocarpa', 'aronia melanocarpa'], file, {
    ref: [
      refRow('aronia melanocarpa', { common_name: 'black chokeberry' }),
      refRow('photinia melanocarpa', { usda_symbol: 'PHME13', growth_habit: 'Shrub', common_name: 'other name' }),
    ],
    states: [stateRow('aronia melanocarpa', 'CT')],
    soil: [soilRow('aronia melanocarpa')],
    wildSp: [{ species_key: 'photinia melanocarpa', genus: 'Photinia', lepidoptera_species_count: 5 }],
    photos: [{ species_key: 'photinia melanocarpa', image_url: 'https://example.org/p.jpg', source: 'inat' }],
    invasive: [],
  });
  assert.deepEqual(lookupKeys.sort(), ['aronia melanocarpa', 'photinia melanocarpa']);
  assert.equal(records.length, 1);
  const r = records[0];
  assert.equal(r.key, 'aronia melanocarpa');
  assert.equal(r.scientific_name, 'Aronia melanocarpa');
  assert.deepEqual(r.synonyms, ['Photinia melanocarpa']);
  assert.equal(r.common_name, 'black chokeberry'); // the page's own value wins
  assert.equal(r.usda_symbol, 'PHME13'); // gaps are filled from the other name
  assert.equal(r.usda.growth_habit, 'Shrub');
  assert.equal(r.soil.sample_count, 1);
  assert.equal(r.wildlife.level, 'species');
  assert.equal(r.wildlife.genus, 'Aronia');
  assert.equal(r.photo.src, 'https://example.org/p.jpg');
  assert.equal(r.states_as, undefined); // the state records are under the page's own name
});

test('a page is made for the kept name even when only the other name has data', () => {
  const file = { merge: { 'eupatoriadelphus dubius': 'eutrochium dubium', 'monarda bradburyana': 'monarda bradburiana' } };
  const { records } = build(['eupatoriadelphus dubius', 'monarda bradburyana'], file, {
    ref: [refRow('eupatoriadelphus dubius', { common_name: 'coastal plain joe pye weed' }), refRow('monarda bradburiana', { common_name: 'eastern beebalm' })],
    states: [stateRow('eutrochium dubium', 'CT'), stateRow('monarda bradburiana', 'MO')],
    soil: [soilRow('monarda bradburyana')],
  });
  const r = bySlug(records);
  assert.deepEqual(Object.keys(r).sort(), ['eutrochium-dubium', 'monarda-bradburiana']);
  assert.equal(r['eutrochium-dubium'].scientific_name, 'Eutrochium dubium');
  assert.equal(r['eutrochium-dubium'].common_name, 'coastal plain joe pye weed');
  assert.deepEqual(r['eutrochium-dubium'].states, { CT: 'native' });
  assert.equal(r['monarda-bradburiana'].soil.sample_count, 1);
  assert.deepEqual(r['monarda-bradburiana'].synonyms, ['Monarda bradburyana']);
});

test('state records filed under the other name are used and credited', () => {
  const file = { merge: { 'micranthes virginiensis': 'saxifraga virginiensis' } };
  const { records } = build(['saxifraga virginiensis'], file, {
    ref: [refRow('saxifraga virginiensis')],
    states: [stateRow('micranthes virginiensis', 'CT'), stateRow('micranthes virginiensis', 'NY')],
  });
  assert.deepEqual(records[0].states, { CT: 'native', NY: 'native' });
  assert.equal(records[0].state_source, 'BONAP');
  assert.deepEqual(records[0].states_as, ['Micranthes virginiensis']);
  assert.deepEqual(records[0].synonyms, ['Micranthes virginiensis']);
});

test('states_from borrows state records only', () => {
  const file = { states_from: { 'athyrium filix-femina': ['athyrium angustum', 'athyrium asplenioides'] } };
  const { records, lookupKeys } = build(['athyrium filix-femina'], file, {
    ref: [refRow('athyrium filix-femina', { native_status_na: 'AK, CAN, L48, N, Native' }), refRow('athyrium angustum', { common_name: 'northern lady fern' })],
    states: [
      stateRow('athyrium filix-femina', 'AK', 'native', 'USDA-traits'),
      stateRow('athyrium angustum', 'CT'),
      stateRow('athyrium angustum', 'VA', 'introduced'),
      stateRow('athyrium asplenioides', 'VA'),
    ],
    invasive: [{ species_key: 'athyrium angustum', state_code: 'XX', designation: 'Listed', source: 's', source_url: null }],
    photos: [{ species_key: 'athyrium angustum', image_url: 'https://example.org/a.jpg' }],
  });
  assert.equal(lookupKeys.length, 3);
  assert.equal(records.length, 1);
  const r = records[0];
  assert.deepEqual(r.states, { AK: 'native', CT: 'native', VA: 'native' }); // native beats introduced
  assert.equal(r.state_source, 'mixed');
  assert.deepEqual(r.states_as, ['Athyrium angustum', 'Athyrium asplenioides']);
  assert.equal(r.synonyms, undefined);
  assert.equal(r.common_name, null);
  assert.deepEqual(r.invasive, []);
  assert.equal(r.photo, null);
});

test('Alaska-only records worked out from the USDA string are dropped when the plant is also in the lower 48', () => {
  const ak = [{ state_code: 'AK', status: 'native', source: 'USDA-traits', from: 'aruncus dioicus' }];
  assert.deepEqual(combineStates(ak, 'aruncus dioicus', 'AK, CAN, L48, N, Native'), { states: {}, state_source: null, states_as: [] });
  // an Alaska-only plant keeps its record
  assert.deepEqual(combineStates(ak, 'x y', 'AK, CAN, N, Native').states, { AK: 'native' });
  // and so does one with BONAP records beside it
  const mixed = [...ak, { state_code: 'CT', status: 'native', source: 'BONAP', from: 'aruncus dioicus' }];
  const out = combineStates(mixed, 'aruncus dioicus', 'AK, CAN, L48, N, Native');
  assert.deepEqual(out.states, { AK: 'native', CT: 'native' });
  assert.equal(out.state_source, 'mixed');
});

test('when both names have soil samples each keeps its page, with a warning', () => {
  const file = { merge: { 'photinia melanocarpa': 'aronia melanocarpa' } };
  const { records, warnings } = build(['photinia melanocarpa', 'aronia melanocarpa'], file, {
    ref: [refRow('aronia melanocarpa'), refRow('photinia melanocarpa')],
    states: [stateRow('aronia melanocarpa', 'CT')],
    soil: [soilRow('aronia melanocarpa', 2), soilRow('photinia melanocarpa', 1)],
  });
  assert.equal(warnings.length, 1);
  assert.match(warnings[0], /photinia melanocarpa/);
  const r = bySlug(records);
  assert.equal(r['aronia-melanocarpa'].soil.sample_count, 2);
  assert.equal(r['aronia-melanocarpa'].synonyms, undefined);
  assert.equal(r['photinia-melanocarpa'].soil.sample_count, 1);
  assert.deepEqual(r['photinia-melanocarpa'].states, {});
});

test('a featured name with no data at all gets no page', () => {
  const { records } = build(['nothing here'], {}, {});
  assert.equal(records.length, 0);
});

test('bad alias files are refused', () => {
  assert.throws(() => readAliases({ merge: { 'a b': 'c d', 'c d': 'e f' } }), /both a page name and another name/);
  assert.throws(() => readAliases({ merge: { 'a b': 'a b' } }), /merged into itself/);
  assert.throws(() => readAliases({ merge: { 'Aronia melanocarpa': 'a b' } }), /lowercase genus \+ epithet/);
  assert.throws(() => readAliases({ merge: { 'a b': 'c d' }, states_from: { 'a b': ['e f'] } }), /no page to borrow/);
  assert.throws(() => readAliases({ states_from: { 'a b': 'c d' } }), /must list/);
});

test('name-aliases.json is valid and every merged name has a redirect', () => {
  const aliases = readAliases(aliasFile);
  assert.ok(aliases.merge.size > 0);
  const toml = read('../netlify.toml').replace(/\r\n/g, '\n');
  for (const [alias, page] of aliases.merge) {
    const rule = `from = "/species/${slugify(alias)}"\n  to = "/species/${slugify(page)}/"\n  status = 301`;
    assert.ok(toml.includes(rule), `netlify.toml needs a redirect from /species/${slugify(alias)} to /species/${slugify(page)}/`);
  }
  // no page borrows state records from a name that is merged away
  for (const sources of aliases.statesFrom.values()) {
    for (const s of sources) assert.ok(!aliases.merge.has(s), `${s} is merged into another page`);
  }
});
