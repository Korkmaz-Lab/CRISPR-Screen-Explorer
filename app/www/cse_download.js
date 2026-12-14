// cse_download.js — the "Download" menu above each plot (CRISPR Screen Explorer; GPL-3.0-or-later).
// PNG: plotly's own export at 2x. SVG and PDF: vector. The screen view draws dots with WebGL ("scattergl"), which
// plotly would put into an SVG as one embedded picture, so for SVG/PDF the figure is redrawn off-screen with
// ordinary SVG dots ("scatter") at the size shown. PDF: that SVG is turned into a PDF page by svg2pdf.js + jsPDF
// (MIT licence, app/www/vendor/), all in the browser.
// Every format is made from a copy of the figure (the plot on the page is not changed), with two options:
// details: the picked gene's hover text written above the plot (layout.meta.cse_gene, which the server sets);
// full: the axes as plotly's "reset axes" would set them, instead of the zoomed or panned view.
(function () {
  var AXES = ['xaxis', 'yaxis'];
  // Zoomed or panned, by plotly's own rule for its reset button: an axis with a starting range (_rangeInitial, set when
  // the figure fixes its range) differs from it; one without has left autorange.
  window.cseZoomed = function (gd) {
    var full = gd && gd._fullLayout; if (!full) return false;
    return AXES.some(function (k) {
      var ax = full[k]; if (!ax) return false;
      if (ax._rangeInitial) return ax.range[0] !== ax._rangeInitial[0] || ax.range[1] !== ax._rangeInitial[1];
      return ax.autorange === false;
    });
  };
  function figure(gd, opts, vector) {
    opts = opts || {};
    var full = gd._fullLayout;
    var data = gd.data.map(function (t) {
      var c = Object.assign({}, t);
      if (vector && c.type === 'scattergl') c.type = 'scatter';
      return c;
    });
    // A deep copy: plotly writes ranges back into the layout objects it is given.
    var layout = Object.assign(JSON.parse(JSON.stringify(gd.layout)), { width: full.width, height: full.height });
    AXES.forEach(function (k) {
      var ax = full[k]; if (!ax) return;
      layout[k] = layout[k] || {};
      if (opts.full && !ax._rangeInitial) { delete layout[k].range; layout[k].autorange = true; }
      else { layout[k].range = (opts.full ? ax._rangeInitial : ax.range).slice(); layout[k].autorange = false; }
    });
    // The header above the plot area (so that it covers no dots or labels): the screen
    // ("Screen N · author") in bold, and with the tick box the picked gene's hover text on one line, its parts joined
    // by " · " and wrapped at the plot's width. Placed above the figure's own top margin (which may hold a legend),
    // which grows to make room; the gene stays ringed and named in the plot.
    var meta = layout.meta || {}, lines = [];
    if (meta.cse_screen) lines.push('<b>' + meta.cse_screen + '</b>');
    var g = meta.cse_gene;
    if (opts.details && g) {
      // Without bold: in the PDF (svg2pdf) the text after a bold part of a line would go onto a new line.
      var plain = function (x) { return x.replace(/<[^>]+>/g, ''); };
      var parts = String(g.text).split('<br>').map(plain), perLine = Math.max(30, Math.floor(full.width / 6.6)), cur = '';
      parts.forEach(function (p) {
        var next = cur ? cur + ' · ' + p : p;
        if (cur && plain(next).length > perLine) { lines.push(cur); cur = p; } else cur = next;
      });
      if (cur) lines.push(cur);
    }
    if (lines.length) {
      var top = (layout.margin && layout.margin.t != null) ? layout.margin.t : full.margin.t;
      var extra = 16 * lines.length + 10;
      layout.margin = Object.assign({}, layout.margin || {}, { t: top + extra });
      layout.height = full.height + extra;
      layout.annotations = (layout.annotations || []).concat([{
        text: lines.join('<br>'), xref: 'paper', yref: 'paper', x: 0, xanchor: 'left', y: 1, yanchor: 'bottom',
        yshift: top, align: 'left', showarrow: false, font: { size: 12, color: '#212529' }
      }]);
    }
    return { data: data, layout: layout };
  }
  function svgText(gd, opts) {
    return (function (f) { return Plotly.toImage(f, { format: 'svg', width: f.layout.width, height: f.layout.height }); })(figure(gd, opts, true))
      .then(function (url) { return decodeURIComponent(url.replace(/^data:image\/svg\+xml,/, '')); });
  }
  // Returns a Promise of a Blob for one plot in one format.
  // opts: { details: true/false, full: true/false }; without it, the plot as shown and no header line for the gene.
  window.cseExport = function (plotId, format, opts) {
    var gd = document.getElementById(plotId);
    if (!gd || !gd.data) return Promise.reject(new Error('plot not drawn: ' + plotId));
    if (format === 'png') {
      return (function (f) { return Plotly.toImage(f, { format: 'png', scale: 2, width: f.layout.width, height: f.layout.height }); })(figure(gd, opts, false))
        .then(function (url) { return fetch(url).then(function (r) { return r.blob(); }); });
    }
    if (format === 'svg') {
      return svgText(gd, opts).then(function (txt) { return new Blob([txt], { type: 'image/svg+xml' }); });
    }
    if (format === 'pdf') {
      if (!window.jspdf || !window.jspdf.jsPDF) return Promise.reject(new Error('missing'));
      return svgText(gd, opts).then(function (txt) {
        // PDF's built-in fonts have no "−" (U+2212, plotly's minus) and not plotly's font: use "-" and Helvetica.
        // The same for the arrows of the axis words: written as "<-" and "->" (escaped for the SVG text).
        txt = txt.replace(/\u2212/g, '-').replace(/\u2190/g, '&lt;-').replace(/\u2192/g, '-&gt;')
          .replace(/font-family:\s*[^;"]*/g, 'font-family: helvetica');
        var holder = document.createElement('div');
        holder.style.cssText = 'position:absolute;left:-10000px;top:0;';
        holder.innerHTML = txt;
        document.body.appendChild(holder);
        var el = holder.querySelector('svg');
        var w = +el.getAttribute('width'), h = +el.getAttribute('height');   // the header makes the file taller than the plot
        var doc = new window.jspdf.jsPDF({ orientation: w > h ? 'landscape' : 'portrait', unit: 'pt', format: [w, h], compress: true });   // compressed: a large screen's PDF goes from megabytes to a fraction of one
        return doc.svg(el, { x: 0, y: 0, width: w, height: h })
          .then(function () { return doc.output('blob'); })
          .finally(function () { holder.remove(); });
      });
    }
    return Promise.reject(new Error('unknown format: ' + format));
  };
  function save(blob, name) {
    var a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = name;
    document.body.appendChild(a); a.click(); a.remove();
    setTimeout(function () { URL.revokeObjectURL(a.href); }, 2000);
  }
  document.addEventListener('click', function (ev) {
    var item = ev.target.closest('.cse-dl-item');
    if (!item) return;
    ev.preventDefault();
    var fmt = item.dataset.format;
    if (item.dataset.busy === '1') return;   // a second click while a file is being made saves nothing twice
    item.dataset.busy = '1';
    // The menu's choices; the file name gets the gene's symbol with its details, and "_zoomed" for a zoomed view.
    var menu = item.closest('.cse-dl-menu'), gd = document.getElementById(item.dataset.plot);
    var tick = menu && menu.querySelector('.cse-dl-gene'), fullPick = menu && menu.querySelector('.cse-dl-zoom input[value="full"]');
    var opts = { details: !!(tick && tick.checked), full: !!(fullPick && fullPick.checked) };
    var zoomedView = window.cseZoomed(gd) && !opts.full;
    var name = item.dataset.filename + (opts.details && item.dataset.symbol ? '_' + item.dataset.symbol : '') + (zoomedView ? '_zoomed' : '');
    window.cseExport(item.dataset.plot, fmt, opts)
      .then(function (blob) { save(blob, name + '.' + fmt); })
      .catch(function (e) {
        console.error(e);
        alert(fmt === 'pdf' && e.message === 'missing' ? item.dataset.missing : item.dataset.failed);
      })
      .finally(function () { item.dataset.busy = ''; });
  });
  // On opening a plot's menu, the view choices are shown only while the plot is zoomed or panned ("As shown"
  // picked again each time); the line under the choices only when a choice is shown.
  document.addEventListener('show.bs.dropdown', function (ev) {
    var dd = ev.target.closest('.dropdown'), menu = dd && dd.querySelector('.cse-dl-menu');
    if (!menu) return;
    var item = menu.querySelector('.cse-dl-item'), gd = item && document.getElementById(item.dataset.plot);
    var zoomed = window.cseZoomed(gd), z = menu.querySelector('.cse-dl-zoom'), sep = menu.querySelector('.cse-dl-sep');
    if (z) { z.hidden = !zoomed; var shown = z.querySelector('input[value="shown"]'); if (shown) shown.checked = true; }
    if (sep) sep.hidden = !(zoomed || menu.querySelector('.cse-dl-gene'));
  });
})();
