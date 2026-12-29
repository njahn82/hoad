// Which choices of the data viewer have articles together, so that the lists offer only
// those. Reads choices.json, written by R/viewer.R: for all articles and for each
// agreement the publishers and countries, with a bit for each year and access type, and
// the institutions that take part. What a journal has is known once its file is loaded.
export const ACCESS = ['hybrid open access', 'fully open access', 'subscription'];
const ALL_BITS = 2 ** 31 - 1;

export function startChoices(D, lists) {
  const unpack = (text) => text.split(';').map((x) => x.split(' ').map(Number));
  const at = new Map(D.ids.map((id, k) => [id, k])), rows = new Map(), all = unpack(D.all);
  const rowsOf = (k) => { if (!rows.has(k)) rows.set(k, unpack(D.agreements[k])); return rows.get(k); };
  const inst = new Map(lists.institutions.map((x, k) => [x.id, k])), taking = new Map();
  const takesPart = (k, i) => { if (!taking.has(k)) taking.set(k, new Set(D.institutions[k].split(' ').map(Number))); return taking.get(k).has(i); };
  // the name of an institution ends with its country; those with "u:" are all in Germany
  const homes = new Set(D.countries), home = (id) => { const c = id.startsWith('u:') ? 'Germany' : lists.institutions[inst.get(id)].label.split(', ').at(-1); return homes.has(c) ? c : null; };
  const wanted = (p) => {
    const y = p.year ? D.years.indexOf(+p.year) : -1, a = ACCESS.indexOf(p.access);
    let bits = p.year ? 7 * 2 ** (3 * y) : ALL_BITS;
    if (a >= 0) bits &= D.years.reduce((s, _, k) => s + 2 ** (3 * k + a), 0);
    // licences and metadata are of open access articles only
    if (['licences', 'metadata'].includes(p.show)) bits &= ~D.years.reduce((s, _, k) => s + 2 ** (3 * k + 2), 0);
    return bits;
  };
  const ids = (p) => (p.agreement ? p.agreement.split('|') : []);
  // `j`: the chosen journal, { publisher, bits, agreements }; agreements: a set of IDs or null
  function combined(p, j) {
    const own = ids(p), bits = wanted(p) & (j?.bits ?? ALL_BITS), pub = p.publisher ? D.publishers.indexOf(p.publisher) : -1, c = p.country ? D.countries.indexOf(p.country) : -1;
    if (j && p.publisher && j.publisher !== p.publisher) return false;
    if (own.some((id) => !at.has(id))) return true; // not in the list: the query tells
    if (j?.agreements && own.length && !own.some((id) => j.agreements.has(id))) return false;
    if ((p.country && c < 0) || (p.publisher && pub < 0)) return false;
    const has = (list) => list.some(([x, y, b]) => y === c && (pub < 0 || x === pub) && (b & bits));
    return own.length ? own.some((id) => has(rowsOf(at.get(id)))) : has(all);
  }
  // An institution that is not in the list fits everything
  function placed(p) {
    if (!inst.has(p.institution)) return true;
    const own = ids(p), from = home(p.institution);
    if (p.country && from && from !== p.country) return false;
    return !own.length || own.some((id) => !at.has(id) || takesPart(at.get(id), inst.get(p.institution)));
  }
  return { fits: (p, j) => combined(p, j) && placed(p), placed };
}

// The bits of a journal, from its numbers per year in journals.json.gz
export const journalBits = (v) => v.split(';').reduce((sum, x, k) => {
  if (!x) return sum;
  if (x[0] === 'f') return sum + 2 * 2 ** (3 * k);
  const [n, open] = x.split(',').map(Number);
  return sum + ((open > 0 ? 1 : 0) + (n > open ? 4 : 0)) * 2 ** (3 * k);
}, 0);
