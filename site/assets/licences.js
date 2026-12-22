// Licence columns per year (chapter 2 of the overview), for all publishers or
// the one picked in the menu; on the page of one publisher there is no menu and
// the numbers have no link. Data from #lic-data, written by licence_block().
(function () {
  const D = JSON.parse(document.getElementById('lic-data').textContent);
  const pick = document.getElementById('lic-pub');
  // on a country page: the country's licences; its publishers have no query yet.
  // On a publisher page the same with countries
  const own = D.country || D.query;
  const country = D.query ? D.root + D.query : `${D.root}data/#question=country-licences&country=${D.country}&back=licences&at=countries/${D.country}/`;
  const names = ['CC BY', 'Other CC licence', 'CC BY-NC-ND'];
  const C = (x) => Math.round(x).toLocaleString('en-US');
  const P = (x) => Math.round(100 * x) + '%';
  const K = (x) => (x >= 1e4 ? Math.round(x / 1e3) + 'k' : C(x));
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => '&#' + c.charCodeAt(0) + ';');
  const enc = (s) => encodeURIComponent(s).replace(/'/g, '%27');
  const mark = (c) => `<i class='oa-tip-mark' style='background:${c}'></i>`;
  const row = (l, v, n, c, cls = '') => `<tr class='${cls}'><td>${c ? mark(c) : ''}${l}</td><td class='num'>${v}</td><td class='num note'>${n}</td></tr>`;

  // columns in articles, on one scale for both panels (the largest column)
  const tot = (v) => (v ? v[0] + v[1] + v[2] : 0);
  function panel(el, d, type, label, pub, max) {
    const cols = [D.col.cc_by, D.col.other_cc, D.col.nc_nd];
    const room = Math.max(el.clientHeight - 47, 100); // px for the columns, without count and year
    const narrow = matchMedia('(max-width: 760px)').matches; // smaller type, see components.css
    const bars = D.years.map((y) => {
      const v = (d && d[y]) || [0, 0, 0], t = v[0] + v[1] + v[2];
      const title = `${label}, ${oaTables.year(y)}`;
      if (!t) return `<div class='oa-lic-col' data-tip="${esc(`<div class='oa-tip'><b>${esc(title)}</b><table>${row('No CC-licensed articles', '', '')}</table></div>`)}"><span class='oa-lic-stack'><span class='oa-lic-n'>0</span></span><span class='oa-lic-year'>${oaTables.year(y).replace(' ', '<br>')}</span></div>`;
      // the number of CC-licensed articles, linked to the row in the data viewer
      const go = !pick ? '' : pub
        ? own ? '' : `${D.root}data/#question=licences&back=licences&pub=${enc(pub)}&all_publisher=${enc(pub)}&mark=cc_licensed&row.pub_year=${y}&row.journal_type=${type === 'full' ? 'fully%20open' : 'hybrid'}`
        : own ? `${country}&mark=cc_licensed&row.pub_year=${y}&row.journal_type=${type === 'full' ? 'fully%20open' : 'hybrid'}`
        : `${D.root}data/#question=chart-licences&mark=cc_licensed&row.pub_year=${y}&row.journal_type=${type === 'full' ? 'full_oa' : 'hybrid'}`;
      const n = !go ? `<span class='oa-lic-n'>${K(t)}</span>` : `<a class='oa-lic-n' href='${go}' title='${C(t)} CC-licensed articles: open the numbers'>${K(t)}</a>`;
      const rows = [2, 1, 0].map((i) => row(names[i], C(v[i]), P(v[i] / t), cols[i])).join('') + row('CC-licensed', C(t), '', '', 'total');
      const by = v[0] / t;
      // the share in bold where the CC BY part is tall enough to hold it
      const fits = (room * v[0]) / max >= (narrow ? 17 : 20) || (by < 0.12 && (room * t) / max >= 40);
      const seg = v.map((n, i) => `<i style='height:${(100 * n) / t}%;background:${cols[i]}'>${i === 0 && fits ? `<b class='${by < 0.12 ? 'low' : ''}'>${P(by)}</b>` : ''}</i>`).join('');
      return `<div class='oa-lic-col'><span class='oa-lic-stack'>${n}<span class='oa-lic-bar' style='height:calc((100% - 22px) * ${(t / max).toFixed(4)})' data-tip="${esc(`<div class='oa-tip'><b>${esc(title)}</b><table>${rows}</table></div>`)}">${seg}</span></span><span class='oa-lic-year'>${oaTables.year(y).replace(' ', '<br>')}</span></div>`;
    });
    const none = D.years.every((y) => !(d && d[y] && d[y][0] + d[y][1] + d[y][2]));
    el.innerHTML = none
      ? `<p class='oa-fig-note'>No CC-licensed articles in ${label.toLowerCase()}.</p>`
      : bars.join('');
    el.classList.toggle('oa-lic-none', none);
  }

  // the field takes a publisher's name, typed or picked from the suggestions
  const names2 = Object.keys(D.pubs || {});
  const find = (text, loose) => {
    const t = text.trim().toLowerCase();
    if (!t) return '';
    const hit = names2.find((n) => n.toLowerCase() === t);
    if (hit || !loose) return hit;
    const some = names2.filter((n) => n.toLowerCase().includes(t));
    return some.length === 1 ? some[0] : undefined;
  };
  let shown = null;
  function draw() {
    const pub = pick ? find(pick.value) : '';
    if (pub === undefined || pub === shown) return;
    shown = pub;
    const d = pub ? D.pubs[pub] : D.all;
    const max = Math.max(1, ...D.years.flatMap((y) => [tot(d && d.hybrid && d.hybrid[y]), tot(d && d.full && d.full[y])]));
    panel(document.getElementById('lic-hybrid'), d && d.hybrid, 'hybrid', 'Hybrid journals', pub, max);
    panel(document.getElementById('lic-full'), d && d.full, 'full', 'Fully open journals', pub, max);
    // the query under the chart follows the menu; the way back keeps the pick
    const q = document.querySelector('#licences .oa-open-query');
    if (q && pick && !own) q.href = pub ? `${D.root}data/#question=licences&back=licences&pub=${enc(pub)}&all_publisher=${enc(pub)}` : `${D.root}data/#question=chart-licences`;
  }

  if (!pick) return draw();
  const back = new URLSearchParams(location.search).get('pub');
  if (back && D.pubs[back]) pick.value = back;
  pick.addEventListener('input', draw);
  // on Enter or leaving the field: take a single match, else go back to the last pick
  pick.addEventListener('change', () => {
    const pub = find(pick.value, true);
    pick.value = pub === undefined ? shown || '' : pub;
    draw();
  });
  draw();
})();
