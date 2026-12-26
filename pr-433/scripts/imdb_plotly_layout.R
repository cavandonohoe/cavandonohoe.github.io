# Permanent labels stay readable on narrow screens without horizontal overflow.
imdb_plotly_layout <- function(widget, titles, labels, left_margin, axis_title,
                               compact_axis_title, compact_row_height = 68) {
  htmlwidgets::onRender(widget, "
function(el, x, data) {
  let lastWidth = 0;
  let timer;
  let applying = false;
  const desktopRange = x.layout.xaxis.range.slice();
  const maxValue = Math.max.apply(null, el.data[0].x);
  function update() {
    const width = el.clientWidth;
    if (!width || applying) return;
    const compact = width < 600;
    const height = compact ? data.titles.length * data.rowHeight + 120 : 650;
    const instance = HTMLWidgets.getInstance(el);
    // The R binding caches its original 650px height and reuses it on resize.
    // Keep that cached height in sync, so it cannot squash the mobile rows.
    if (instance) instance.height = height;
    if (width === lastWidth && el.clientHeight === height && el.layout.height === height) return;
    lastWidth = width;
    applying = true;
    el.style.height = height + 'px';
    const annotations = compact ? data.titles.map(function(title, i) {
      return {
        xref: 'paper', x: 0, xanchor: 'left',
        yref: 'y', y: title, yshift: 14, yanchor: 'bottom',
        text: '<b>' + data.safeTitles[i] + '</b><br>' + data.labels[i].replace(/<br[^>]*>/gi, ' · ')
          .replace('exceptional episodes', 'episodes').replace('series votes', 'votes'),
        showarrow: false, align: 'left', font: {size: 12}, captureevents: true
      };
    }) : [];
    if (!compact) closeCard();
    Plotly.restyle(el, {
      // Phones get a wrapped card instead of a tooltip wider than the screen.
      hoverinfo: compact ? 'none' : 'text',
      textposition: compact ? 'none' : 'outside',
      width: compact ? 18 / data.rowHeight : 0.8
    }).then(function() {
      return Plotly.relayout(el, {
        width: width, height: height, dragmode: false,
        margin: {l: compact ? 12 : data.leftMargin, r: 20, t: 60, b: 60},
        'yaxis.showticklabels': !compact,
        'xaxis.title.text': compact ? data.compactAxisTitle : data.axisTitle,
        'xaxis.range': compact ? [0, maxValue * 1.08] : desktopRange,
        annotations: annotations
      });
    }).finally(function() {
      applying = false;
      schedule();
    });
  }
  // Tapping a bar or its label on a phone lists the show's episodes below that row.
  const card = document.createElement('div');
  card.className = 'imdb-episode-card';
  card.setAttribute('role', 'region');
  card.setAttribute('aria-live', 'polite');
  card.hidden = true;
  el.parentNode.style.position = 'relative';
  el.parentNode.appendChild(card);
  let openIndex = -1;
  function closeCard() {
    card.hidden = true;
    openIndex = -1;
  }
  function openCard(i) {
    if (el.clientWidth >= 600 || i < 0) return;
    if (i === openIndex) return closeCard();
    const hover = el.data[0].hovertext;
    if (!hover || !hover[i]) return;
    openIndex = i;
    card.innerHTML = '<button type=\"button\" aria-label=\"Close\">&times;</button>' + hover[i];
    card.querySelector('button').addEventListener('click', closeCard);
    const ya = el._fullLayout.yaxis;
    const rowY = ya.l2p(ya.d2l(data.titles[i])) + ya._offset;
    card.style.top = (el.offsetTop + rowY + 16) + 'px';
    card.hidden = false;
    card.scrollTop = 0;
    card.scrollIntoView({block: 'nearest', behavior: 'smooth'});
  }
  el.on('plotly_click', function(ev) {
    if (ev && ev.points && ev.points.length) openCard(ev.points[0].pointNumber);
  });
  el.on('plotly_clickannotation', function(ev) { openCard(ev.index); });
  function schedule() {
    clearTimeout(timer);
    timer = setTimeout(update, 50);
  }
  update();
  window.addEventListener('resize', schedule);
  el.on('plotly_afterplot', schedule);
  const observer = new ResizeObserver(schedule);
  observer.observe(el);
}
", data = list(
    titles = as.character(titles), safeTitles = htmltools::htmlEscape(as.character(titles)),
    labels = labels, leftMargin = left_margin, axisTitle = axis_title,
    compactAxisTitle = compact_axis_title, rowHeight = compact_row_height
  ))
}
