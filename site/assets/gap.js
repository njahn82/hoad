// Chapter 4 of the overview: licence metadata gaps, as in hoaddash. Per publisher the open access
// share in hybrid journals by CC licences in Crossref and by the status "hybrid" in OpenAlex,
// and the difference in percentage points. Data from #gap-data, written by gap_block():
// per publisher the years, separated by ";", each with articles, open in Crossref, in OpenAlex.
(function () {
  const D = JSON.parse(document.getElementById('gap-data').textContent);
  const { count: C, esc, fold, words, fits } = oaTables;
  const year = document.getElementById('gap-year'), search = document.getElementById('gap-search');
  let sort = '', up = false; // '': by number of articles
  const box = document.getElementById('gap-rows');
  const pages = oaTables.pager(box.closest('.oa-chg-scroll'), () => draw());
  const share = (x) => (100 * x).toFixed(1) + '%';
  const points = (x) => { const r = Math.round(1000 * x) / 10; return (r > 0 ? '+' : r < 0 ? '\u2212' : '') + Math.abs(r).toFixed(1) + ' pp'; };
  const bar = (x, c) => `<span class='oa-gap-share'>${share(x)}<span><i style='width:${(100 * x).toFixed(1)}%;background:${c}'></i></span></span>`;
  const line = (l, v, x, c) => `<tr><td><i class='oa-tip-mark' style='background:${c}'></i>${l}</td><td class='num'>${v}</td><td class='num note'>${x}</td></tr>`;

  function draw() {
    const i = D.years.indexOf(+year.value), typed = words(search.value);
    const rows = Object.entries(D.pubs).flatMap(([name, v]) => {
      const [n, a, b] = v.split(';')[i].split(',').map(Number);
      return n && fits(fold(name), typed) ? [{ name, n, a, b, cr: a / n, ox: b / n, d: (a - b) / n }] : [];
    }).sort((x, y) => (sort ? (up ? 1 : -1) * (x[sort] - y[sort]) : 0) || y.n - x.n);
    box.innerHTML = pages.show(rows).map((r) => {
      const tip = `<div class='oa-tip'><b>${esc(r.name)}, ${oaTables.year(year.value)}</b><table>${line('Open access in Crossref', C(r.a), share(r.cr), D.col.cr)}${line('Open access in OpenAlex', C(r.b), share(r.ox), D.col.ox)}` +
        `<tr class='total'><td>Articles in hybrid journals</td><td class='num'>${C(r.n)}</td><td></td></tr></table></div>`;
      return `<tr data-tip="${esc(tip)}"><td>${D.pages[r.name] ? `<a class='oa-who-link oa-own' href='${esc(D.pages[r.name])}'>${esc(r.name)}</a>` : esc(r.name)}</td>` +
        `<td class='num'>${bar(r.cr, D.col.cr)}</td><td class='num'>${bar(r.ox, D.col.ox)}</td><td class='num'><b${Math.abs(r.d) < 0.0005 ? " class='oa-lcmp-zero'" : ''}>${points(r.d)}</b></td></tr>`;
    }).join('') || "<tr><td colspan='4' class='oa-fig-note'>No publisher found.</td></tr>";
    document.querySelectorAll('.oa-gaps [data-sort]').forEach((b) => {
      b.setAttribute('aria-pressed', b.dataset.sort === sort);
      b.closest('th').setAttribute('aria-sort', b.dataset.sort === sort ? (up ? 'ascending' : 'descending') : 'none');
    });
  }
  const again = () => { pages.page = 0; draw(); };
  year.addEventListener('change', again);
  search.addEventListener('input', again);
  // the largest gap first: OpenAlex above Crossref is a negative difference
  document.querySelectorAll('.oa-gaps [data-sort]').forEach((b) => b.addEventListener('click', () => { const k = b.dataset.sort; up = k === sort ? !up : k === 'd'; sort = k; again(); }));
  draw();
})();
