// Tables of the overview: cells, tooltips and the rows per year are drawn here
// from plain numbers (#who-data, #md-data), which keeps the page small. Also the
// pager of the two publisher tables. Loaded before the tables, so not deferred.
const oaTables = (() => {
  const last = +document.currentScript.dataset.last; // the last complete year
  const year = (y) => (+y > last ? `${y} so far` : `${y}`);
  const C = (x) => Math.round(x).toLocaleString('en-US');
  // as pct() in R: half to even, so table and tooltip never disagree
  const even = (x) => { const f = Math.floor(x), d = +(x - f).toFixed(9); return d === 0.5 ? f + (f % 2) : Math.round(x); };
  const P = (a, b) => (b > 0 ? `${even((100 * a) / b)}%` : '–');
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => `&#${c.charCodeAt(0)};`);
  const row = (l, v, colour, cls = '') => `<tr class='${cls}'><td><i class='oa-tip-mark' style='background:${colour || 'transparent'}'></i>${l}</td><td class='num'>${v}</td></tr>`;
  const tip = (t, rows) => esc(`<div class='oa-tip'><b>${esc(t)}</b><table>${rows}</table></div>`);
  const cache = {};
  const data = (id) => (cache[id] ??= JSON.parse(document.getElementById(id).textContent));

  // Chapter 3. Per key and year: articles, subscription, hybrid open access,
  // fully open access, eligible under an agreement (est.)
  const whoTrend = (key) => { const D = data('who-data'); return trend(D.keys[key].name, D.keys[key].v, D); };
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
  function whoYears(key) {
    const D = data('who-data'), { v, all } = D.keys[key], td = (x, cls = 'num') => `<td class="${cls}">${x}</td>`;
    const head = ['Year', 'Articles', 'Share of all', D.lab.closed, D.lab.open, D.lab.full_oa, 'Open access'].map((x) => `<th>${x}</th>`).join('');
    const body = v.map(([n, sub, hyb, full, agr], i) => `<tr><td>${year(D.years[i])}</td>${td(C(n))}${td(P(n, D.all[i]))}${td(P(sub, n))}${td(P(hyb, n))}${td(P(full, n))}${td(`<b>${P(hyb + full, n)}</b>`)}${td(P(agr, n), 'num oa-est')}</tr>`);
    return `<table class="oa-drill"><thead><tr>${head}<th class="oa-est">Eligible (est.)</th></tr></thead><tbody>${body.reverse().join('')}</tbody></table>`;
  }

  // Chapter 4. Per publisher and year: CC-licensed articles, then those with
  // each kind of information, in the order of D.vars
  function metadata(publisher, variable) {
    const D = data('md-data'), at = Object.keys(D.vars).indexOf(variable) + 1, v = D.pubs[publisher], w = 7, gap = 2, h = 18;
    const cols = v.map((r, i) => {
      const x = i * (w + gap), s = r[0] > 0 ? r[at] / r[0] : 0;
      const t = tip(`${publisher} ${year(D.years[i])}`, row(D.vars[variable], P(r[at], r[0])) + row('CC-licensed articles', C(r[0])));
      return `<g data-tip="${t}"><rect x="${x}" y="0" width="${w}" height="${h}" fill="#EBEBEB"/>${s > 0 ? `<rect x="${x}" y="${(h * (1 - s)).toFixed(2)}" width="${w}" height="${(h * s).toFixed(2)}" fill="${D.col}"/>` : ''}</g>`;
    });
    const now = v[D.years.indexOf(last)], W = v.length * (w + gap) - gap;
    return `<div class="oa-md-cell"><span>${P(now[at], now[0])}</span><svg class="oa-md-mini" viewBox="0 0 ${W} ${h}" width="${W}" height="${h}" aria-hidden="true">${cols.join('')}</svg></div>`;
  }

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
      return `${start}${td(C(r.i))}${td(`<a href="${esc(go)}" title="Per year in the data viewer, with the articles">${C(r.a)}</a>`)}${td(P(r.o, r.a))}</tr>`;
    });
    return `<table class="oa-drill"><thead><tr>${head}</tr></thead><tbody>${body.join('')}</tbody></table>`;
  }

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
  return { year, whoTrend, whoYears, metadata, month, agreements, pager, trend, tip, tipRow: row, load, count: C, share: P, esc };
})();
