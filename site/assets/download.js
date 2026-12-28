// "PNG" and "SVG" in the menu "Download" below a chart and in its enlarged view: the picture is made
// from the page as it stands, with its heading, key and source, so no image files are
// needed and it follows the year or publisher the reader has picked. A PNG is at least
// 3,000 pixels wide.
(() => {
  const NS = 'http://www.w3.org/2000/svg', SMALLEST = 3000, MARGIN = 28;
  const CHART = '.oa-wide, .oa-medium, .oa-narrow, .oa-lic-plot, #chg-all, .oa-fig [role="img"], .oa-map, .oa-zoom-chart';
  const seen = (el) => el.getClientRects().length > 0;
  const text = (el) => (el?.textContent ?? '').replace(/\s+/g, ' ').trim();

  // The charts between two of these lines, each with its caption and key
  function chartsOf(use) {
    const all = [...document.querySelectorAll('.oa-use')];
    const before = all[all.indexOf(use) - 1], after = (a, b) => a.compareDocumentPosition(b) & Node.DOCUMENT_POSITION_FOLLOWING;
    const near = (el) => after(el, use) && (!before || after(before, el));
    const charts = [...document.querySelectorAll(CHART)].filter((el) => near(el) && !el.closest('.oa-zoom, table'));
    if (!charts.length) return [];
    const keys = [...document.querySelectorAll('.oa-keys, .oa-lic-legend, .oa-fig-note')].filter((el) => near(el) && !el.closest('table, .oa-list, .oa-zoom'));
    const parts = [...charts, ...keys].map((el) => el.closest('figure') ?? el);
    return [...new Set(parts)].filter((el) => !parts.some((other) => other !== el && other.contains(el)));
  }

  const make = (name, attrs, content) => {
    const el = document.createElementNS(NS, name);
    for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, typeof v === 'number' ? +v.toFixed(2) : v);
    if (content !== undefined) el.textContent = content;
    return el;
  };
  const ruler = document.createElement('canvas').getContext('2d');
  const clear = (colour) => !colour || colour === 'transparent' || /, 0\)$/.test(colour);

  // A chart drawn by R is SVG already; without what is only for the page
  function chart(svg, box, x0, y0) {
    const copy = svg.cloneNode(true);
    for (const el of copy.querySelectorAll('*')) {
      if (el.matches('script, style') || (el.getAttribute('fill') === 'transparent' && !el.getAttribute('stroke'))) { el.remove(); continue; }
      for (const a of ['onclick', 'title', 'data-id', 'class', 'nonce']) el.removeAttribute(a);
    }
    for (const { name } of [...copy.attributes]) if (name !== 'viewBox') copy.removeAttribute(name);
    for (const [k, v] of Object.entries({ x: box.left - x0, y: box.top - y0, width: box.width, height: box.height })) copy.setAttribute(k, +v.toFixed(2));
    return copy;
  }

  // Text of the page, one element per line on the screen
  function words(node, out, x0, y0) {
    const css = getComputedStyle(node.parentElement), range = document.createRange(), lines = [];
    for (const m of node.data.matchAll(/\S+\s*/g)) {
      range.setStart(node, m.index); range.setEnd(node, m.index + m[0].trimEnd().length);
      const r = range.getBoundingClientRect(), last = lines.at(-1);
      if (!r.width) continue;
      if (last && Math.abs(last.top - r.top) < 2) last.text += ` ${m[0].trim()}`; else lines.push({ top: r.top, left: r.left, text: m[0].trim() });
    }
    ruler.font = `${css.fontWeight} ${css.fontSize} ${css.fontFamily}`;
    const up = ruler.measureText('x').fontBoundingBoxAscent;
    for (const l of lines) out.append(make('text', { x: l.left - x0, y: l.top - y0 + up, fill: css.color, 'font-size': css.fontSize, 'font-weight': css.fontWeight }, l.text));
  }

  // Columns, bars and keys that the page draws with boxes
  function draw(el, out, x0, y0) {
    if (!seen(el) || el.matches('.oa-from, input, select, script, .oa-chg-scroll, .oa-chg-head')) return;
    const r = el.getBoundingClientRect(), css = getComputedStyle(el), at = { x: r.left - x0, y: r.top - y0 };
    if (el.matches('svg')) { out.append(chart(el, r, x0, y0)); return; }
    const two = css.backgroundImage.match(/rgba?\([^)]+\)/g);
    if (two) [two[0], two.at(-1)].forEach((fill, i) => out.append(make('rect', { x: at.x + (i * r.width) / 2, y: at.y, width: r.width / 2, height: r.height, fill })));
    else if (!clear(css.backgroundColor) && r.height) out.append(make('rect', { ...at, width: r.width, height: r.height, fill: css.backgroundColor }));
    if (css.boxShadow.includes('inset')) out.append(make('rect', { ...at, width: r.width, height: 1, fill: '#fff' }));
    for (const [side, x, y, w, h] of [['Top', 0, 0, r.width, 0], ['Bottom', 0, r.height, r.width, 0], ['Left', 0, 0, 0, r.height], ['Right', r.width, 0, 0, r.height]]) {
      const wide = parseFloat(css[`border${side}Width`]);
      if (wide && css[`border${side}Style`] !== 'none') out.append(make('rect', { x: at.x + x - (side === 'Right' ? wide : 0), y: at.y + y - (side === 'Bottom' ? wide : 0), width: w || wide, height: h || wide, fill: css[`border${side}Color`] }));
    }
    for (const child of el.childNodes) {
      if (child.nodeType === Node.TEXT_NODE) words(child, out, x0, y0);
      else if (child.nodeType === Node.ELEMENT_NODE) draw(child, out, x0, y0);
    }
    // the zero lines, drawn by the stylesheet
    for (const which of ['::before', '::after']) {
      const line = getComputedStyle(el, which), px = (k) => parseFloat(line[k]) || 0;
      if (line.content === 'none' || line.position !== 'absolute') continue;
      if (px('borderTopWidth')) out.append(make('rect', { x: at.x, y: r.bottom - y0 - px('bottom') - 1, width: r.width, height: 1, fill: line.borderTopColor }));
      else if (px('borderLeftWidth')) out.append(make('rect', { x: at.x + px('left'), y: at.y + px('top'), width: 1, height: r.height - px('top') - px('bottom'), fill: line.borderLeftColor }));
    }
  }

  // The heading above a chart and the text below it, without what only helps on the page
  function wording(use, first) {
    const box = use.closest('.oa-zoom-box');
    const page = document.querySelector('.oa-crumbs') ? document.title.replace(/ – HOAD$/, '') : ''; // "Germany", nothing on the overview
    if (box) return { page, title: text(box.querySelector('.oa-zoom-title')), intro: text(box.querySelector(':scope > .oa-q-answer')), source: text(document.querySelector('.oa-use-rel')) };
    let title, intro = [];
    for (const el of (first.closest('section') ?? document.querySelector('main')).querySelectorAll('h1, h2, h3, p.oa-intro')) {
      if (!(el.compareDocumentPosition(first) & Node.DOCUMENT_POSITION_FOLLOWING)) break;
      if (el.matches('p')) intro.push(text(el)); else { title = text(el); intro = []; }
    }
    const kept = intro.join(' ').split(/(?<=\.)\s+(?=[A-Z])/).filter((s) => !/^(Click|The small chart|All publishers:|.* in bold have)|hover|you choose/.test(s));
    return { page, title: title ?? text(document.querySelector('h1')), intro: kept.join(' ').replace(', linked to the numbers', ''), source: text(use.querySelector('.oa-use-rel')) };
  }

  let fonts;
  const font = () => (fonts ??= Promise.all([...document.styleSheets].flatMap((sheet) => { try { return [...sheet.cssRules]; } catch { return []; } })
    .filter((rule) => rule instanceof CSSFontFaceRule && rule.style.src.includes('public-sans-latin')).map(async (rule) => {
      const file = rule.style.src.match(/url\("?([^")]+)"?\)/)[1];
      const blob = await (await fetch(new URL(file, rule.parentStyleSheet.href))).blob();
      const data = await new Promise((done) => { const r = new FileReader(); r.onload = () => done(r.result); r.readAsDataURL(blob); });
      return `@font-face{font-family:"Public Sans";font-weight:400 700;src:url("${data}") format("woff2");unicode-range:${rule.style.getPropertyValue('unicode-range')}}`;
    })).then((rules) => rules.join('')));

  async function picture(use) {
    const box = use.closest('.oa-zoom-box');
    const parts = (box ? [...box.querySelectorAll('.oa-zoom-chart')] : chartsOf(use)).filter(seen);
    const rects = parts.map((el) => el.getBoundingClientRect());
    const x0 = Math.min(...rects.map((r) => r.left)), y0 = Math.min(...rects.map((r) => r.top));
    // a figure can be wider than its chart, so the picture ends where the drawing does
    const width = Math.max(...rects.map((r) => r.right)) - x0, height = Math.max(...rects.map((r) => r.bottom)) - y0;
    const { page, title, intro, source } = wording(use, parts[0]);
    const svg = make('svg', { xmlns: NS, 'font-family': "'Public Sans', Arial, sans-serif" });
    let y = MARGIN;
    const write = (string, size, weight, fill, after) => {
      ruler.font = `${weight} ${size}px "Public Sans"`;
      const lines = [''];
      for (const word of string.split(' ')) {
        const longer = `${lines.at(-1)} ${word}`.trim();
        if (lines.at(-1) && ruler.measureText(longer).width > Math.min(width, 760)) lines.push(word); else lines[lines.length - 1] = longer;
      }
      if (string) for (const l of lines) { y += size * 1.4; svg.append(make('text', { x: MARGIN, y: y - size * 0.35, fill, 'font-size': size, 'font-weight': weight }, l)); }
      if (string) y += after;
    };
    write(page, 13, 400, '#6A6A6A', 2);
    write(title, 19, 600, '#121417', 6);
    write(intro, 13, 400, '#6A6A6A', 0);
    y += 18;
    const body = make('g', { transform: `translate(${MARGIN} ${y.toFixed(1)})` });
    for (const el of parts) draw(el, body, x0, y0);
    svg.append(body);
    y += height + 22;
    write(source, 12, 400, '#6A6A6A', 0);
    write(`Hybrid Open Access Dashboard, ${location.host}${location.pathname.replace(/index\.html$/, '')}`, 12, 400, '#6A6A6A', 0);
    const w = Math.ceil(width + 2 * MARGIN), h = Math.ceil(y + MARGIN - 6);
    svg.prepend(make('style', {}, await font()), make('rect', { width: w, height: h, fill: '#fff' }));
    for (const [k, v] of Object.entries({ width: w, height: h, viewBox: `0 0 ${w} ${h}` })) svg.setAttribute(k, v);
    const slug = [page, title].join(' ').normalize('NFD').replace(/[^\w ]/g, '').trim().toLowerCase().split(/\s+/).slice(0, 8).join('-');
    return { code: new XMLSerializer().serializeToString(svg), w, h, name: `hoad-${slug}` };
  }

  async function png({ code, w, h }) {
    const img = new Image();
    img.src = URL.createObjectURL(new Blob([code], { type: 'image/svg+xml' }));
    await img.decode();
    await new Promise((done) => setTimeout(done, 150)); // Safari reads the font a moment later
    const scale = Math.min(Math.max(3, SMALLEST / w), Math.sqrt(16e6 / (w * h))); // the largest canvas on an iPhone
    const canvas = Object.assign(document.createElement('canvas'), { width: Math.round(w * scale), height: Math.round(h * scale) });
    canvas.getContext('2d').drawImage(img, 0, 0, canvas.width, canvas.height);
    URL.revokeObjectURL(img.src);
    return new Promise((done) => canvas.toBlob(done, 'image/png'));
  }

  async function save(button) {
    const type = button.textContent.toLowerCase();
    button.disabled = true;
    try {
      const pic = await picture(button.closest('.oa-use, .oa-zoom-save'));
      const blob = type === 'png' ? await png(pic) : new Blob([pic.code], { type: 'image/svg+xml' });
      const link = Object.assign(document.createElement('a'), { href: URL.createObjectURL(blob), download: `${pic.name}.${type}` });
      link.click();
      setTimeout(() => URL.revokeObjectURL(link.href), 1e4);
    } finally { button.disabled = false; }
  }
  window.oaPicture = { picture, png }; // for checks

  const buttons = () => ['PNG', 'SVG'].map((type) => {
    const b = Object.assign(document.createElement('button'), { type: 'button', textContent: type, title: `Download the chart as ${type}` });
    b.addEventListener('click', () => save(b));
    return b;
  });
  const group = (name) => {
    const g = Object.assign(document.createElement('div'), { className: 'oa-dl-group' });
    g.append(Object.assign(document.createElement('span'), { textContent: name }), ...buttons());
    return g;
  };
  for (const use of document.querySelectorAll('.oa-use')) {
    const menu = use.querySelector('.oa-dl-menu'), files = menu?.querySelectorAll('a') ?? [];
    if (menu && chartsOf(use).length) menu.prepend(group('Chart'));
    else if (files.length === 1) { // one file and no chart: no menu
      files[0].textContent = `Download ${files[0].textContent}`;
      menu.parentElement.replaceWith(files[0]);
    }
  }
  // A menu closes after a choice, on Escape and with a click elsewhere
  const close = (except) => { for (const d of document.querySelectorAll('.oa-dl[open]')) if (d !== except) d.open = false; };
  addEventListener('click', (e) => close(e.target.closest('.oa-dl-menu :is(a, button)') ? null : e.target.closest('.oa-dl')));
  addEventListener('keydown', (e) => {
    const open = e.key === 'Escape' && document.querySelector('.oa-dl[open]');
    if (open) { close(); open.firstElementChild.focus(); }
  });
  for (const box of document.querySelectorAll('.oa-zoom-box')) {
    if (!box.querySelector('.oa-zoom-chart')) continue;
    const line = Object.assign(document.createElement('div'), { className: 'oa-zoom-save' });
    const more = box.querySelector(':scope > .oa-q-more');
    if (more) line.append(more);
    line.append(Object.assign(document.createElement('span'), { textContent: 'Download' }), ...buttons());
    box.append(line);
  }
})();
