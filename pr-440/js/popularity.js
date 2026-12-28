// Popularity markers for the Projects dropdown and the homepage project cards.
//
// data/page_views.json holds only the rank order of page keys (most visited
// first, last 30 days; refreshed daily by update_page_views.yml). Each set of
// links is ranked among itself: a heat dot on every ranked dropdown item and a
// "Top 5" badge on the five most visited homepage cards.
(function() {
  var TOP = 5;

  function siteRoot() {
    var brand = document.querySelector('.navbar-brand');
    return new URL(brand ? brand.getAttribute('href') || '.' : '.', location.href);
  }

  // Mirrors card_key() in scripts/project_cards.R.
  function pageKey(href, root) {
    var u;
    try { u = new URL(href, location.href); } catch (e) { return null; }
    var base = root.pathname.replace(/[^/]*$/, '');
    if (u.origin === location.origin && u.pathname.indexOf(base) === 0) {
      return u.pathname.slice(base.length)
        .replace(/(^|\/)index(\.html)?$/, '$1')
        .replace(/\.html$/, '');
    }
    if (u.protocol === 'http:' || u.protocol === 'https:') {
      return (u.protocol + '//' + u.host + u.pathname).replace(/\/+$/, '');
    }
    return null;
  }

  // Rank each link among the given set; returns [{el, rank}] for ranked links.
  function rankLinks(links, ranking, root) {
    var pos = {};
    ranking.forEach(function(k, i) { pos[k] = i; });
    var seen = {};
    var hits = [];
    links.forEach(function(a) {
      var k = pageKey(a.getAttribute('href'), root);
      if (k === null || !(k in pos)) return;
      hits.push({ el: a, key: k, pos: pos[k] });
    });
    hits.sort(function(x, y) { return x.pos - y.pos; });
    var rank = 0;
    hits.forEach(function(h) {
      if (!(h.key in seen)) seen[h.key] = ++rank;
      h.rank = seen[h.key];
    });
    hits.forEach(function(h) { h.total = rank; });
    return hits;
  }

  function heatLevel(rank, total) {
    if (rank <= TOP) return 4;
    var f = (rank - TOP) / Math.max(1, total - TOP);
    return f <= 1 / 3 ? 3 : f <= 2 / 3 ? 2 : 1;
  }

  function label(rank) {
    return '#' + rank + ' most visited, last 30 days';
  }

  function markDropdown(ranking, root) {
    var menu = null;
    [].slice.call(document.querySelectorAll('.navbar .dropdown')).forEach(function(d) {
      var toggle = d.querySelector('.dropdown-toggle');
      if (toggle && toggle.textContent.trim() === 'Projects') menu = d;
    });
    if (!menu) return;
    var links = [].slice.call(menu.querySelectorAll('.dropdown-menu a[href]'));
    rankLinks(links, ranking, root).forEach(function(h) {
      var dot = document.createElement('span');
      dot.className = 'pop-dot pop-heat-' + heatLevel(h.rank, h.total);
      dot.title = label(h.rank);
      dot.setAttribute('aria-label', label(h.rank));
      h.el.appendChild(dot);
    });
  }

  function markCards(ranking, root) {
    var cards = [].slice.call(document.querySelectorAll('.project-card[href]'));
    rankLinks(cards, ranking, root).forEach(function(h) {
      if (h.rank > TOP) return;
      var badge = document.createElement('span');
      badge.className = 'pop-badge';
      badge.textContent = 'Top ' + TOP;
      badge.title = label(h.rank);
      h.el.appendChild(badge);
    });
  }

  function run() {
    var root = siteRoot();
    fetch(new URL('data/page_views.json', root))
      .then(function(r) { return r.ok ? r.json() : null; })
      .then(function(data) {
        if (!data || !Array.isArray(data.ranking)) return;
        markDropdown(data.ranking, root);
        markCards(data.ranking, root);
      })
      .catch(function() {});
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', run);
  } else {
    run();
  }
})();
