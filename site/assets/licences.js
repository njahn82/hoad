// Licence columns per year (chapter 2 of the overview), for all publishers or
// the one picked in the menu; on the page of an agreement there is no menu. Data from #lic-data, written by licence_block().
(function () {
  const D = JSON.parse(document.getElementById('lic-data').textContent);
  const pick = document.getElementById('lic-pub');
  const parts = ['cc_by', 'other_cc', 'nc_nd', 'none']; // from the bottom up; none: no CC licence in Crossref
  const C = (x) => Math.round(x).toLocaleString('en-US');
  const P = (x) => Math.round(100 * x) + '%';
  const K = (x) => (x >= 1e4 ? Math.round(x / 1e3) + 'k' : C(x));
  const esc = (s) => String(s).replace(/[&<>"']/g, (c) => '&#' + c.charCodeAt(0) + ';');
  const enc = (s) => encodeURIComponent(s).replace(/'/g, '%27');
  // the numbers in the data viewer; the way back keeps the pick
  const link = (pub) => D.link + (pub ? `&${D.by}=${enc(pub)}&pub=${enc(pub)}` : '');
  const mark = (c) => `<i class='oa-tip-mark' style='background:${c}'></i>`;
  const row = (l, v, n, c, cls = '') => `<tr class='${cls}'><td>${c ? mark(c) : ''}${l}</td><td class='num'>${v}</td><td class='num note'>${n}</td></tr>`;

  // columns in articles, on one scale for both panels (the largest column)
  const tot = (v) => (v ? v.reduce((a, b) => a + b, 0) : 0);
  function panel(el, d, type, label, pub, max) {
    const cols = parts.map((k) => D.col[k]);
    const room = Math.max(el.clientHeight - 47, 100); // px for the columns, without count and year
    const narrow = matchMedia('(max-width: 760px)').matches; // smaller type, see components.css
    const bars = D.years.map((y) => {
      const v = (d && d[y]) || [0, 0, 0, 0], t = tot(v);
      const title = `${label}, ${oaTables.year(y)}`;
      if (!t) return `<div class='oa-lic-col' data-tip="${esc(`<div class='oa-tip'><b>${esc(title)}</b><table>${row('No open access articles', '', '')}</table></div>`)}"><span class='oa-lic-stack'><span class='oa-lic-n'>0</span></span><span class='oa-lic-year'>${oaTables.year(y).replace(' ', '<br>')}</span></div>`;
      // the number of open access articles, linked to the row in the data viewer
      const go = `${link(pub)}${type === 'all' ? '' : `&access=${type === 'full' ? 'fully' : 'hybrid'}%20open%20access`}&mark=open_access&row.year=${y}`;
      const n = `<a class='oa-lic-n' href='${go}' title='${C(t)} open access articles. Open in the data viewer'>${K(t)}</a>`;
      const rows = [3, 2, 1, 0].filter((i) => v[i] || i < 3).map((i) => row(D.lab[parts[i]], C(v[i]), P(v[i] / t), cols[i])).join('') + row('Open access articles', C(t), '', '', 'total');
      const by = v[0] / t;
      // the share in bold where the CC BY part is tall enough to hold it
      const fits = (room * v[0]) / max >= (narrow ? 17 : 20) || (by < 0.12 && (room * t) / max >= 40);
      // on paper the columns are lower, 133 px instead of 203 (components.css)
      const tight = by >= 0.12 && (133 * v[0]) / max < 20;
      const seg = v.map((n, i) => `<i style='height:${(100 * n) / t}%;background:${cols[i]}'>${i === 0 && fits ? `<b class='${by < 0.12 ? 'low' : tight ? 'tight' : ''}'>${P(by)}</b>` : ''}</i>`).join('');
      return `<div class='oa-lic-col'><span class='oa-lic-stack'>${n}<span class='oa-lic-bar' style='height:calc((100% - 22px) * ${(t / max).toFixed(4)})' data-tip="${esc(`<div class='oa-tip'><b>${esc(title)}</b><table>${rows}</table></div>`)}">${seg}</span></span><span class='oa-lic-year'>${oaTables.year(y).replace(' ', '<br>')}</span></div>`;
    });
    const none = D.years.every((y) => !tot(d && d[y]));
    // an agreement without fully open journals: the empty place keeps its size and says so
    const said = none && type === 'full' && D.none;
    el.innerHTML = said ? `<p>${esc(D.none)}</p>` : none
      ? `<p class='oa-fig-note'>No open access articles in ${label.toLowerCase()}.</p>`
      : bars.join('');
    el.classList.toggle('oa-lic-none', none && !said);
    el.classList.toggle('oa-lic-empty', !!said);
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
    // one panel by journal type, or a single one on some agreement pages
    const panels = [['hybrid', 'Hybrid journals'], ['full', 'Fully open journals'], ['all', 'All journals']].filter(([type]) => document.getElementById(`lic-${type}`));
    const max = Math.max(1, ...D.years.flatMap((y) => panels.map(([type]) => tot(d && d[type] && d[type][y]))));
    for (const [type, label] of panels) panel(document.getElementById(`lic-${type}`), d && d[type], type, label, pub, max);
    // the link under the chart follows the menu
    const q = document.querySelector('#licences .oa-open-query');
    if (q) q.href = link(pub);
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
