// Chapter 4 of the overview: articles in all journals with a CC licence in
// Crossref, and open access according to OpenAlex. Data from #gap-data, written by gap_block().
(function () {
  const D = JSON.parse(document.getElementById('gap-data').textContent);
  const year = document.getElementById('gap-year'), search = document.getElementById('gap-search');
  let sort = 'n';
  const pages = oaTables.pager(document.getElementById('gap-rows').closest('.oa-chg-scroll'), () => draw());
  const C = (x) => Math.round(x).toLocaleString('en-US');
  const P = (x) => Math.round(100 * x) + '%';
  const pts = (x) => { const r = Math.round(x); return (r > 0 ? '+' : r < 0 ? '\u2212' : '') + Math.abs(r); };
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => '&#' + c.charCodeAt(0) + ';');
  const mark = (c) => `<i class='oa-tip-mark' style='background:${c || 'transparent'}'></i>`;
  const row = (l, v, c, cls = '') => `<tr class='${cls}'><td>${mark(c)}${l}</td><td class='num'>${v}</td></tr>`;
  const tip = (t, rows) => `<div class='oa-tip'><b>${esc(t)}</b><table>${rows}</table></div>`;
  const tipRows = (v) => row('Crossref', P(v[1] / v[0]), D.col.cr) + row('OpenAlex', P(v[2] / v[0]), D.col.ox) +
    row('Difference, points', (100 * (v[1] - v[2]) / v[0]).toFixed(1).replace('-', '\u2212'), null, 'total') + row('Articles', C(v[0]));

  function draw() {
    const y = year.value, t = D.total[y];
    // all publishers: one bar for Crossref, one for OpenAlex, from zero
    const cr = t[1] / t[0], ox = t[2] / t[0], top = Math.max(cr, ox) * 1.25;
    document.getElementById('gap-all-cap').textContent = `All ${D.n} publishers, all journals, ${oaTables.year(y)}`;
    document.getElementById('gap-all').innerHTML = [['Crossref', cr, D.col.cr], ['OpenAlex', ox, D.col.ox]].map(([l, s, c]) =>
      `<div class='oa-gap-row' data-tip="${esc(tip(`All publishers, ${oaTables.year(y)}`, tipRows(t)))}"><span>${l}</span><span class='oa-gap-track'><i style='width:${(100 * s) / top}%;background:${c}'></i><b style='left:calc(${(100 * s) / top}% + 6px)'>${P(s)}</b></span></div>`).join('');
    const d = Math.round(100 * (cr - ox));
    document.getElementById('gap-all-note').textContent = d === 0 ? 'No difference in points.' : `${Math.abs(d)} point${Math.abs(d) === 1 ? '' : 's'} ${d < 0 ? 'fewer' : 'more'} in Crossref. ${C(t[0])} articles.`;
    // each publisher: articles, both shares and the difference, as plain numbers
    document.getElementById('gap-pub-cap').textContent = `By publisher: Crossref minus OpenAlex, ${oaTables.year(y)}`;
    document.getElementById('gap-th-n').textContent = 'Articles';
    const q = search.value.trim().toLowerCase();
    let rows = Object.keys(D.pubs).map((n) => { const v = D.pubs[n][y]; return v && v[0] > 0 ? { n, v, d: (100 * (v[1] - v[2])) / v[0] } : null; }).filter(Boolean);
    rows = rows.filter((r) => !q || r.n.toLowerCase().includes(q))
      .sort((a, b) => (sort === 'n' ? b.v[0] - a.v[0] : a.d - b.d));
    const share = (x) => (100 * x).toFixed(1) + '%';
    const one = (x) => { const r = Math.round(10 * x) / 10; return r === 0 ? "<span class='oa-lcmp-zero'>0.0</span>" : (r > 0 ? '+' : '\u2212') + Math.abs(r).toFixed(1); };
    document.getElementById('gap-rows').innerHTML = pages.show(rows).map((r) =>
      `<tr data-tip="${esc(tip(r.n, tipRows(r.v)))}"><td title='${esc(r.n)}'>${D.pages[r.n] ? `<a class='oa-who-link oa-own' title='${esc(r.n)} has its own page' href='${esc(D.pages[r.n])}'>${esc(r.n)}</a>` : esc(r.n)}</td><td class='num'>${C(r.v[0])}</td>` +
      `<td class='num'>${share(r.v[1] / r.v[0])}</td><td class='num'>${share(r.v[2] / r.v[0])}</td><td class='num'><b>${one(r.d)}</b></td></tr>`
    ).join('') || "<tr><td colspan='5' class='oa-fig-note'>No publisher found.</td></tr>";
    document.querySelectorAll('.oa-lcmp [data-sort]').forEach((b) => b.setAttribute('aria-pressed', b.dataset.sort === sort));
  }
  year.addEventListener('change', draw);
  search.addEventListener('input', () => { pages.page = 0; draw(); });
  document.querySelectorAll('.oa-lcmp [data-sort]').forEach((b) => b.addEventListener('click', () => { sort = b.dataset.sort; pages.page = 0; draw(); }));
  draw();
})();
