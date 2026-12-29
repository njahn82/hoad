// Tabs of a chapter, written by tab_block(). Each table keeps its own address: a link to
// #institutions opens that tab, also from other pages and on the way back from the data
// viewer. lists.js and articles.js load a table when its tab is open.
(() => {
  const tabs = [...document.querySelectorAll('.oa-tablist [role="tab"]')];
  const of = (id) => tabs.find((t) => t.getAttribute('aria-controls') === id);
  // `go`: also scroll to the chapter, for links from elsewhere
  window.oaTab = (id, go) => {
    const tab = of(id);
    if (!tab) return;
    for (const t of tabs.filter((t) => t.parentNode === tab.parentNode)) {
      t.setAttribute('aria-selected', t === tab);
      t.tabIndex = t === tab ? 0 : -1;
      document.getElementById(t.getAttribute('aria-controls')).hidden = t !== tab;
    }
    if (go) tab.closest('section').scrollIntoView();
  };
  const pick = (tab) => {
    const id = tab.getAttribute('aria-controls');
    history.replaceState(null, '', `${location.pathname}#${id}`);
    oaTab(id);
  };
  for (const list of document.querySelectorAll('.oa-tablist')) {
    list.addEventListener('click', (e) => { const t = e.target.closest('[role="tab"]'); if (t) pick(t); });
    list.addEventListener('keydown', (e) => {
      const own = [...list.children], at = own.indexOf(document.activeElement);
      const to = { ArrowLeft: at - 1, ArrowRight: at + 1, Home: 0, End: own.length - 1 }[e.key];
      if (to === undefined || at < 0) return;
      e.preventDefault();
      const t = own[(to + own.length) % own.length];
      pick(t); t.focus();
    });
  }
  const open = () => { if (of(location.hash.slice(1))) oaTab(location.hash.slice(1), true); };
  addEventListener('hashchange', open);
  addEventListener('popstate', open); // Back and Forward, where the search in the address changes, too
  open();
})();
