// Change in articles since a year the reader chooses, for all and in a table; see change_block()
document.addEventListener('DOMContentLoaded', function(){
  var D = JSON.parse(document.getElementById('chg-data').textContent), keys = ['full_oa', 'open', 'closed'];
  var from = document.getElementById('chg-from'), search = document.getElementById('chg-search'), sort = 'to';
  var pages = oaTables.pager(document.getElementById('chg-rows').closest('.oa-chg-scroll'), draw);
  var big = Object.keys(D.total).some(function(y){ return D.total[y][0] + D.total[y][1] + D.total[y][2] >= 1e6; });
  var M = function(x){ return big ? (x / 1e6).toFixed(2) + 'M' : oaTables.short(x); }; // one unit for all bars
  var sign = function(x, f){ return (x < 0 ? '−' : '+') + f(Math.abs(x)); };
  var C = function(x){ return Math.round(x).toLocaleString('en-US'); };
  var esc = function(s){ return String(s).replace(/[&<>"']/g, function(c){ return '&#' + c.charCodeAt(0) + ';'; }); };
  var mark = function(c){ return "<i class='oa-tip-mark' style='background:" + (c || 'transparent') + "'></i>"; };
  var row = function(l, v, c, cls){ return "<tr class='" + (cls || '') + "'><td>" + mark(c) + l + "</td><td class='num'>" + v + '</td></tr>'; };
  var tip = function(t, rows){ return "<div class='oa-tip'><b>" + esc(t) + '</b><table>' + rows + '</table></div>'; };
  var sum = function(v){ return v[0] + v[1] + v[2]; };
  function draw(){
    var y0 = +from.value, z = D.end, a = D.total[y0], b = D.total[z];
    var ch = keys.map(function(k, i){ return b[i] - a[i]; });
    // all publishers: one bar per journal type, from the zero line
    var lo = Math.min(0, Math.min.apply(null, ch)), hi = Math.max(0, Math.max.apply(null, ch)), w = hi - lo || 1;
    var X = function(v){ return 78 * (v - lo) / w; };
    document.getElementById('chg-all-cap').textContent = D.all + ', change ' + y0 + ' to ' + z;
    document.getElementById('chg-all').innerHTML = keys.map(function(k, i){
      var c = ch[i], l = X(Math.min(0, c)), r = X(Math.max(0, c));
      var t = tip(D.lab[k], row(y0, C(a[i])) + row(z, C(b[i])) + row('Change', sign(c, C), null, 'total'));
      return "<div class='oa-chg-row' data-tip=\"" + esc(t) + "\"><span>" + D.lab[k] + "</span><span class='oa-chg-track' style='--z:" + X(0) + "%'>" +
        "<i style='left:" + l + '%;width:' + Math.max(r - l, 0.3) + '%;background:' + D.col[k] + "'></i><b style='left:calc(" + r + "% + 6px)'>" + sign(c, M) + '</b></span></div>';
    }).join('');
    document.getElementById('chg-all-note').textContent = M(sum(a)) + ' articles in ' + y0 + ', ' + M(sum(b)) + ' in ' + z + '.';
    // each publisher: articles in the end year, change, and the change by type on one scale
    document.getElementById('chg-pub-cap').textContent = 'By ' + D.by + ': articles in ' + z + ', change since ' + y0;
    document.getElementById('chg-th-to').textContent = 'Articles, ' + z;
    document.getElementById('chg-th-oa').textContent = 'Open access, ' + z;
    var words = oaTables.words(search.value);
    var rows = Object.keys(D.pubs).map(function(n){
      var p = D.pubs[n], u = p[y0] || [0, 0, 0], v = p[z] || [0, 0, 0];
      var d = keys.map(function(k, i){ return v[i] - u[i]; });
      return { n: n, to: sum(v), from: sum(u), change: sum(v) - sum(u), d: d, oa: sum(v) ? (v[0] + v[1]) / sum(v) : null };
    });
    var neg = Math.min.apply(null, rows.map(function(r){ return r.d.filter(function(x){ return x < 0; }).reduce(function(s, x){ return s + x; }, 0); }));
    var pos = Math.max.apply(null, rows.map(function(r){ return r.d.filter(function(x){ return x > 0; }).reduce(function(s, x){ return s + x; }, 0); }));
    var S = function(v){ return 2 + 156 * (v - neg) / ((pos - neg) || 1); };
    rows = rows.filter(function(r){ return (r.to > 0 || r.from > 0) && oaTables.fits(oaTables.fold(r.n), words); })
               .sort(function(p, r){ return r[sort] - p[sort]; });
    document.getElementById('chg-rows').innerHTML = pages.show(rows).map(function(r){
      var up = 0, dn = 0, rects = keys.map(function(k, i){
        var x = r.d[i], s, e;
        if (x >= 0) { s = up; e = up + x; up = e; } else { e = dn; s = dn + x; dn = s; }
        return "<rect x='" + S(s).toFixed(2) + "' y='4' height='12' width='" + Math.max(S(e) - S(s), 0).toFixed(2) + "' fill='" + D.col[k] + "'/>";
      }).join('');
      var t = tip(r.n, row('Articles ' + y0, C(r.from)) + row('Articles ' + z, C(r.to)) +
        keys.map(function(k, i){ return row(D.lab[k], sign(r.d[i], C), D.col[k]); }).join('') + row('Change', sign(r.change, C), null, 'total'));
      var own = D.pages[r.n];
      // a name leads to its page, the number of articles to the data viewer
      var go = D.link + '&' + keep() + (D.by === 'country' ? '&country=' + D.codes[r.n] : '&publisher=' + enc(r.n)) + '&mark=articles&row.year=' + z;
      return "<tr><td title='" + esc(r.n) + "'>" + (own ? "<a class='oa-who-link oa-own' title='" + esc(r.n) + " has its own page' href='" + own + "'>" + esc(r.n) + '</a>' : esc(r.n)) + "</td><td class='num'>" + (r.to ? "<a class='oa-number' title='Open in the data viewer' href='" + go + "'>" + C(r.to) + '</a>' : 0) + "</td><td class='num'><b>" + (r.oa == null ? '–' : Math.round(100 * r.oa) + '%') + "</b></td><td class='num'>" + sign(r.change, C) + '</td>' +
        "<td class='bar'><svg viewBox='0 0 160 20' width='160' height='20' role='img' aria-label='Change by journal type' data-tip=\"" + esc(t) + "\">" + rects +
        "<line x1='" + S(0).toFixed(2) + "' x2='" + S(0).toFixed(2) + "' y1='0' y2='20' stroke='#333333'/></svg></td></tr>";
    }).join('') || "<tr><td colspan='5' class='oa-fig-note'>No " + D.by + " found.</td></tr>";
    document.querySelectorAll('.oa-chg-table [data-sort]').forEach(function(btn){ btn.setAttribute('aria-pressed', btn.dataset.sort === sort); });
  }
  // the way back from the data viewer brings the start year, search and order along
  function enc(s){ return encodeURIComponent(s).replace(/'/g, '%27'); }
  function keep(){ var f = search.value.trim();
    return 'back=' + D.back + '&since=' + from.value + (f ? '&find=' + enc(f) : '') + (sort === 'to' ? '' : '&sort=' + sort) + (pages.size ? '&size=' + pages.size : '') + (pages.page ? '&page=' + (pages.page + 1) : ''); }
  var back = new URLSearchParams(location.hash === '#' + D.back ? location.search : '');
  if ([].some.call(from.options, function(o){ return o.value === back.get('since'); })) from.value = back.get('since');
  if (back.get('find')) search.value = back.get('find').slice(0, 80);
  if (back.get('sort') === 'change') sort = 'change';
  pages.size = back.get('size');
  if (/^\d{1,2}$/.test(back.get('page') || '')) pages.page = back.get('page') - 1;
  from.addEventListener('change', draw); search.addEventListener('input', function(){ pages.page = 0; draw(); });
  document.querySelectorAll('.oa-chg-table [data-sort]').forEach(function(btn){ btn.addEventListener('click', function(){ sort = btn.dataset.sort; pages.page = 0; draw(); }); });
  draw();
});
