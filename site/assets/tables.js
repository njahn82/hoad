// Parts of the tables, drawn from plain numbers, which keeps the pages small: mini columns,
// metadata cells, agreements per row, tooltips, the pager and the search. Loaded before the tables, so not deferred.
const oaTables = (() => {
  const last = +document.currentScript.dataset.last; // the last complete year
  const year = (y) => (+y > last ? `${y} so far` : `${y}`);
  const C = (x) => Math.round(x).toLocaleString('en-US');
  // as pct() in R: half to even, so table and tooltip never disagree
  const even = (x) => { const f = Math.floor(x), d = +(x - f).toFixed(9); return d === 0.5 ? f + (f % 2) : Math.round(x); };
  const P = (a, b) => (b > 0 ? `${even((100 * a) / b)}%` : '–');
  // where there is little room, as on the axes of the charts: 820, 9.1k, 627k, 1.97M
  const short = (x) => (x >= 1e6 ? `${(x / 1e6).toFixed(2)}M` : x >= 9950 ? `${Math.round(x / 1e3)}k` : x >= 1e3 ? `${(x / 1e3).toFixed(1)}k` : C(x));
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
  const row = (l, v, colour, cls = '') => `<tr class='${cls}'><td><i class='oa-tip-mark' style='background:${colour || 'transparent'}'></i>${l}</td><td class='num'>${v}</td></tr>`;
  const tip = (t, rows) => esc(`<div class='oa-tip'><b>${esc(t)}</b><table>${rows}</table></div>`);
  const cache = {};
  const data = (id) => (cache[id] ??= JSON.parse(document.getElementById(id).textContent));

  // Cells of the table of all agreements, see agreements_table() in R/components/agreements.R.
  // `c.row`: its columns; `rows` in the data: per year articles, subscription, hybrid, fully open access
  const allAgreements = {
    publisher: (c) => { const to = data('all-agreements').publishers[c.value]; return `${to ? `<a class="oa-who-link oa-own" href="${esc(to)}" title="${esc(c.value)} has its own page">${esc(c.value)}</a>` : esc(c.value)}<span class="oa-also">${esc(c.row.country)}</span>`; },
    // "Tohoku University and 9 others" for an agreement that names all its institutions
    consortium: (c) => { const all = c.value.split(/ *, +/), short = all.length > 3 ? `<span title="${esc(c.value)}">${esc(all[0])} and ${all.length - 1} others</span>` : esc(c.value);
      return short + (c.row.page ? `<a class="oa-who-link oa-own oa-agr-page" href="${data('all-agreements').root}agreements/${c.row.page}/">Agreement page</a>` : ''); },
    // "els2023deal Sep 2023 to Dec 2028 | ...", as the search reads it
    ids: (c) => c.value.split(' | ').map((x) => { const [id, ...term] = x.split(' ');
      return `<div class="oa-period"><a href="${data('all-agreements').registry}${encodeURIComponent(id)}/" title="Entry in the OA Forward Registry">${esc(id)}</a><span class="oa-also">${esc(term.join(' '))}</span></div>`; }).join(''),
    trend: (c) => { const D = data('all-agreements'), v = D.rows[c.row.row]; return v ? trend(`${c.row.publisher}, ${c.row.country}`, v.map((r) => r || [0, 0, 0, 0]), D) : ''; },
  };
  // `rows` per year as above; D: years, lab and col. At least eight columns wide, so the
  // columns of an agreement with few years do not grow
  function trend(name, rows, D) {
    const h = 30, gap = 4, slots = Math.max(rows.length, 8), w = (210 - gap * (slots - 1)) / slots;
    const k = h / Math.max(1, ...rows.map((r) => r[0]));
    const cols = rows.map(([n, sub, hyb, full], i) => {
      const x = (i * (w + gap)).toFixed(2), W = w.toFixed(2);
      const t = tip(`${name} ${year(D.years[i])}`, row('Articles', C(n)) + row(D.lab.closed, P(sub, n), D.col.closed) + row(D.lab.open, P(hyb, n), D.col.open) +
        row(D.lab.full_oa, P(full, n), D.col.full_oa) + row('Open access', P(hyb + full, n), null, 'total'));
      let y = h - (sub + hyb + full) * k;
      const part = (v, c) => { const r = `<rect x="${x}" y="${y.toFixed(2)}" width="${W}" height="${(v * k).toFixed(2)}" fill="${c}"/>`; y += v * k; return r; };
      return `<g data-tip="${t}"><rect x="${x}" y="0" width="${W}" height="${h}" fill="transparent"/>${n ? part(sub, D.col.closed) + part(hyb, D.col.open) + part(full, D.col.full_oa) : `<rect x="${x}" y="${h - 1}" width="${W}" height="1" fill="#DADADA"/>`}</g>`;
    });
    return `<svg class="oa-spark" viewBox="0 0 210 ${h}" width="210" height="${h}" role="img" aria-label="Subscription, hybrid and fully open access by year, ${D.years[0]} to ${D.years.at(-1)}">${cols.join('')}</svg>`;
  }
  // Open metadata in Crossref: the share in the last complete year and small columns for every
  // year. `v`: per year the CC-licensed articles, then those with each kind of information;
  // `at`: which of them, `label`: its name. D: years and col
  function metadataCell(name, v, at, label, D) {
    const w = 7, gap = 2, h = 18;
    const cols = v.map((r, i) => {
      const x = i * (w + gap), s = r[0] > 0 ? r[at] / r[0] : 0;
      const t = tip(`${name} ${year(D.years[i])}`, row(label, P(r[at], r[0])) + row('CC-licensed articles', C(r[0])));
      return `<g data-tip="${t}"><rect x="${x}" y="0" width="${w}" height="${h}" fill="#EBEBEB"/>${s > 0 ? `<rect x="${x}" y="${(h * (1 - s)).toFixed(2)}" width="${w}" height="${(h * s).toFixed(2)}" fill="${D.col}"/>` : ''}</g>`;
    });
    const now = v[D.years.indexOf(last)], W = v.length * (w + gap) - gap;
    return `<div class="oa-md-cell"><span>${P(now[at], now[0])}</span><svg class="oa-md-mini" viewBox="0 0 ${W} ${h}" width="${W}" height="${h}" aria-hidden="true">${cols.join('')}</svg></div>`;
  }
  // the same by publisher, from the numbers in the page, see md_table()
  const metadata = (publisher, variable) => { const D = data('md-data'); return metadataCell(publisher, D.pubs[publisher], Object.keys(D.vars).indexOf(variable) + 1, D.vars[variable], D); };

  // Agreements of a country page: dates as "Dec 2028", and all records of one
  // publisher and consortium. Articles lead to their list in the data viewer.
  const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const month = (iso) => !iso ? 'not known' : iso.length === 4 ? iso : `${MONTHS[iso.slice(5, 7) - 1]} ${iso.slice(0, 4)}`;
  function agreements(key) {
    const D = data('agr-data'), td = (x) => `<td class="num">${x}</td>`;
    const head = ['Agreement', 'Starts', 'Ends', 'Institutions', `Eligible (est.), ${D.years.join(' to ')}`, 'Open access'].map((x) => `<th>${x}</th>`).join('');
    const body = D.keys[key].map((r) => {
      const id = r.known ? `<a href="${D.registry}${encodeURIComponent(r.id)}/" title="Entry in the OA Forward Registry">${esc(r.id)}</a>` : esc(r.id);
      const start = `<tr><td>${id}</td>${td(r.s)}${td(r.e)}`;
      if (!r.lists) return `${start}<td class="num oa-later" colspan="3">no journal and institution lists on record</td></tr>`;
      if (!r.a) return `${start}${td('–')}${td('–')}${td('–')}</tr>`;
      const go = `${D.root}data/#by=year&show=access&agreement=${encodeURIComponent(r.id)}&back=agreements&at=${/(?:countries\/[A-Z]{2}|publishers\/[a-z-]+)\//.exec(location.pathname)?.[0] ?? ''}`;
      return `${start}${td(C(r.i))}${td(`<a class="oa-number" href="${esc(go)}" title="Open in the data viewer">${C(r.a)}</a>`)}${td(P(r.o, r.a))}</tr>`;
    });
    return `<table class="oa-drill"><thead><tr>${head}</tr></thead><tbody>${body.join('')}</tbody></table>`;
  }

  // Search, the same in every table: a row fits if it has all words, in any column. Capitals,
  // accents and umlauts do not matter, and "&" reads as "and". A month belongs to its year, so
  // "Dec 2026" does not find an agreement from January 2026 to December 2028
  const fold = (s) => s.toLowerCase().replace(/&/g, ' and ').replace(/ä|ae/g, 'a').replace(/ö|oe/g, 'o').replace(/ü|ue/g, 'u').replace(/ß/g, 'ss')
    .normalize('NFD').replace(/\p{M}/gu, '').replace(/[^\p{L}\p{N}]+/gu, ' ')
    .replace(/\b(jan(?:uary)?|feb(?:ruary)?|mar(?:ch)?|apr(?:il)?|may|june?|july?|aug(?:ust)?|sep(?:t|tember)?|oct(?:ober)?|nov(?:ember)?|dec(?:ember)?) (\d{4})\b/g, (_, m, y) => m.slice(0, 3) + y).trim();
  const words = (typed) => fold(typed).split(' ').filter(Boolean);
  const fits = (text, words) => words.every((w) => text.includes(w)); // `text`: from fold()
  // For the tables written by R, see oa_reactable(). Dates are searched as they are shown
  const shown = (v) => (/^\d{4}-\d\d-\d\d$/.test(v) ? month(v) : v ?? '');
  const searchRows = (rows, columns, typed) => { const w = words(typed); return rows.filter((r) => fits(fold(columns.map((c) => shown(r.values[c])).join(' | ')), w)); };

  // Pages for a table drawn from an array; looks and reads like the other
  // tables. `after`: the scroll box of the table, `redraw`: draws it again.
  // show(rows) gives the rows of the current page and updates the line below.
  function pager(after, redraw, sizes = [10, 25, 100]) {
    let page = 0, size = sizes[0], pages = 1;
    const box = document.createElement('div');
    box.className = 'oa-pager';
    box.innerHTML = `<span class="oa-pager-rows" role="status"></span><label>Show <select>${sizes.map((s) => `<option>${s}</option>`).join('')}</select></label>` +
      '<span class="oa-pager-nav"><button type="button">Previous</button><span></span><button type="button">Next</button></span>';
    after.after(box);
    const [prev, next] = box.querySelectorAll('button'), where = box.querySelector('.oa-pager-nav span');
    const go = (p) => { page = p; redraw(); };
    prev.addEventListener('click', () => go(page - 1));
    next.addEventListener('click', () => go(page + 1));
    box.querySelector('select').addEventListener('change', (e) => { size = +e.target.value; after.style.minHeight = ''; go(0); });
    return {
      get page() { return page; },
      set page(p) { page = p; },
      get size() { return size === sizes[0] ? '' : size; }, // empty: as at the start
      set size(s) { if (sizes.includes(+s)) box.querySelector('select').value = size = +s; },
      show(rows) {
        pages = Math.max(1, Math.ceil(rows.length / size));
        page = Math.min(Math.max(page, 0), pages - 1);
        const from = page * size, now = rows.slice(from, from + size);
        box.querySelector('.oa-pager-rows').textContent = rows.length ? `${C(from + 1)}–${C(from + now.length)} of ${C(rows.length)} ${rows.length === 1 ? 'row' : 'rows'}` : '0 rows';
        where.textContent = `${C(page + 1)} of ${C(pages)}`;
        prev.disabled = page === 0; next.disabled = page === pages - 1;
        // a short last page keeps the height, so the buttons stay under the pointer
        if (pages > 1 && page < pages - 1) requestAnimationFrame(() => { after.style.minHeight = ''; after.style.minHeight = `${after.offsetHeight}px`; });
        if (pages === 1) after.style.minHeight = '';
        return now;
      },
    };
  }
  // Packed JSON. Some servers unpack .gz files on the way, so look at the first bytes
  async function load(url) {
    const response = await fetch(url);
    if (!response.ok) throw new Error(`${url}: ${response.status}`);
    const blob = await response.blob();
    const [a, b] = new Uint8Array(await blob.slice(0, 2).arrayBuffer());
    const plain = a === 0x1f && b === 0x8b ? blob.stream().pipeThrough(new DecompressionStream('gzip')) : blob.stream();
    return new Response(plain).json();
  }
  return { year, allAgreements, metadata, metadataCell, month, agreements, pager, trend, tip, tipRow: row, load, count: C, share: P, short, esc, fold, words, fits, searchRows };
})();
