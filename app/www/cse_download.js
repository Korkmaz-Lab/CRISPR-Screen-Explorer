// cse_download.js — the "Download" menu above each plot (CRISPR Screen Explorer; GPL-3.0-or-later).
// PNG: plotly's own export at 2x. SVG and PDF: vector. The screen view draws dots with WebGL ("scattergl"), which
// plotly would put into an SVG as one embedded picture, so for SVG/PDF the figure is redrawn off-screen with
// ordinary SVG dots ("scatter") at the size shown. PDF: that SVG is turned into a PDF page by svg2pdf.js + jsPDF
// (MIT licence, app/www/vendor/), all in the browser.
(function () {
  function vectorFigure(gd) {
    var full = gd._fullLayout;
    var data = gd.data.map(function (t) {
      var c = Object.assign({}, t);
      if (c.type === 'scattergl') c.type = 'scatter';
      return c;
    });
    // A deep copy: plotly writes ranges back into the layout objects it is given.
    var layout = Object.assign(JSON.parse(JSON.stringify(gd.layout)), { width: full.width, height: full.height });
    return { data: data, layout: layout };
  }
  function svgText(gd) {
    return Plotly.toImage(vectorFigure(gd), { format: 'svg', width: gd._fullLayout.width, height: gd._fullLayout.height })
      .then(function (url) { return decodeURIComponent(url.replace(/^data:image\/svg\+xml,/, '')); });
  }
  // Returns a Promise of a Blob for one plot in one format.
  window.cseExport = function (plotId, format) {
    var gd = document.getElementById(plotId);
    if (!gd || !gd.data) return Promise.reject(new Error('plot not drawn: ' + plotId));
    if (format === 'png') {
      return Plotly.toImage(gd, { format: 'png', scale: 2, width: gd._fullLayout.width, height: gd._fullLayout.height })
        .then(function (url) { return fetch(url).then(function (r) { return r.blob(); }); });
    }
    if (format === 'svg') {
      return svgText(gd).then(function (txt) { return new Blob([txt], { type: 'image/svg+xml' }); });
    }
    if (format === 'pdf') {
      if (!window.jspdf || !window.jspdf.jsPDF) return Promise.reject(new Error('missing'));
      return svgText(gd).then(function (txt) {
        // PDF's built-in fonts have no "−" (U+2212, plotly's minus) and not plotly's font: use "-" and Helvetica.
        // The same for the arrows of the axis words: written as "<-" and "->" (escaped for the SVG text).
        txt = txt.replace(/\u2212/g, '-').replace(/\u2190/g, '&lt;-').replace(/\u2192/g, '-&gt;')
          .replace(/font-family:\s*[^;"]*/g, 'font-family: helvetica');
        var w = gd._fullLayout.width, h = gd._fullLayout.height;
        var holder = document.createElement('div');
        holder.style.cssText = 'position:absolute;left:-10000px;top:0;';
        holder.innerHTML = txt;
        document.body.appendChild(holder);
        var el = holder.querySelector('svg');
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
    window.cseExport(item.dataset.plot, fmt)
      .then(function (blob) { save(blob, item.dataset.filename + '.' + fmt); })
      .catch(function (e) {
        console.error(e);
        alert(fmt === 'pdf' && e.message === 'missing' ? item.dataset.missing : item.dataset.failed);
      })
      .finally(function () { item.dataset.busy = ''; });
  });
})();
