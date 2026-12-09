// In-app PDF reader for Paper Replications. Any element with data-pdf-view="<url>" (and optional data-pdf-title / data-pdf-num)
// opens the paper in a large dialog, so nobody has to leave the app. The pages are drawn with PDF.js (www/vendor/pdfjs), which
// looks the same in every browser and works on phones; text can be selected and copied. If PDF.js cannot load, the browser's own
// viewer is used, and if that fails too the dialog offers Open and Download. Esc, the X or a click outside closes it and focus
// returns to the button that opened it.
(function () {
  var root = null, lastFocus = null, lib = null, libPromise = null, S = null;
  var ic = function (d) { return '<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">' + d + '</svg>'; };
  var I = { x: '<path d="M18 6 6 18M6 6l12 12"/>', dl: '<path d="M12 3v12m0 0 4-4m-4 4-4-4M5 21h14"/>', open: '<path d="M14 4h6v6M20 4l-9 9M18 14v5a1 1 0 0 1-1 1H5a1 1 0 0 1-1-1V7a1 1 0 0 1 1-1h5"/>',
            plus: '<path d="M12 5v14M5 12h14"/>', minus: '<path d="M5 12h14"/>', fit: '<path d="M4 9V5h4M20 9V5h-4M4 15v4h4M20 15v4h-4"/>', up: '<path d="m6 15 6-6 6 6"/>', down: '<path d="m6 9 6 6 6-6"/>' };
  function tr(s) { return s; }   // the visible words are translated by the app's own i18n observer
  function btn(cls, label, svg, extra) { return '<button type="button" class="btn-k bgh bsm ' + cls + '" aria-label="' + label + '" data-tip="' + label + '"' + (extra || '') + '>' + ic(svg) + '</button>'; }
  function build() {
    root = document.createElement('div'); root.className = 'pr-overlay'; root.hidden = true;
    root.innerHTML =
      '<div class="pr-dialog" role="dialog" aria-modal="true" aria-labelledby="pr-title">' +
        '<div class="pr-bar">' +
          '<span class="pr-num" id="pr-num"></span><div class="pr-title" id="pr-title"></div>' +
          '<a class="btn-k bs bsm pr-open" target="_blank" rel="noopener">' + ic(I.open) + '<span>' + tr('Open in a new tab') + '</span></a>' +
          '<a class="btn-k bs bsm pr-dl" download>' + ic(I.dl) + '<span>' + tr('Download') + '</span></a>' +
          '<button type="button" class="btn-k bgh bsm pr-close" aria-label="Close the paper">' + ic(I.x) + '</button>' +
        '</div>' +
        '<div class="pr-tools" role="toolbar" aria-label="Reader controls">' +
          btn('pr-prev', 'Previous page', I.up) + '<span class="pr-pg"><input class="pr-pgin" inputmode="numeric" aria-label="Page number" value="1"> <span class="pr-pgof">/ 1</span></span>' + btn('pr-next', 'Next page', I.down) +
          '<span class="pr-sep"></span>' + btn('pr-zout', 'Zoom out', I.minus) + '<span class="pr-zv" aria-live="polite">100%</span>' + btn('pr-zin', 'Zoom in', I.plus) + btn('pr-fit', 'Fit to width', I.fit) +
        '</div>' +
        '<div class="pr-stage loading"><div class="pr-loading" aria-live="polite">' + tr('Loading the paper…') + '</div><div class="pr-scroll" tabindex="0" aria-label="Paper pages"><div class="pr-pages"></div></div>' +
          '<div class="pr-fallback" hidden><div class="pr-fb-t">' + tr('This browser cannot show the PDF here.') + '</div><div class="pr-fb-s">' + tr('Open it in a new tab or download it to read the paper.') + '</div></div></div>' +
      '</div>';
    document.body.appendChild(root);
    root.addEventListener('mousedown', function (e) { if (e.target === root) close(); });
    root.querySelector('.pr-close').addEventListener('click', close);
    root.querySelector('.pr-prev').addEventListener('click', function () { goto(S.cur - 1); });
    root.querySelector('.pr-next').addEventListener('click', function () { goto(S.cur + 1); });
    root.querySelector('.pr-zin').addEventListener('click', function () { zoom(S.z * 1.2); });
    root.querySelector('.pr-zout').addEventListener('click', function () { zoom(S.z / 1.2); });
    root.querySelector('.pr-fit').addEventListener('click', function () { zoom(1); });
    var pgin = root.querySelector('.pr-pgin');
    pgin.addEventListener('keydown', function (e) { if (e.key === 'Enter') { goto(parseInt(pgin.value, 10) || S.cur); root.querySelector('.pr-scroll').focus(); } e.stopPropagation(); });
    pgin.addEventListener('focus', function () { pgin.select(); });
    root.addEventListener('keydown', function (e) {
      if (e.key === 'Escape') { e.preventDefault(); close(); return; }
      if (e.key === 'Tab') {
        var f = root.querySelectorAll('a[href],button,input,[tabindex="0"]'); if (!f.length) return; var a = f[0], z = f[f.length - 1];
        if (e.shiftKey && document.activeElement === a) { e.preventDefault(); z.focus(); } else if (!e.shiftKey && document.activeElement === z) { e.preventDefault(); a.focus(); }
        return;
      }
      if (e.target && e.target.tagName === 'INPUT') return;
      if (e.key === '+' || e.key === '=') { e.preventDefault(); zoom(S.z * 1.2); }
      else if (e.key === '-') { e.preventDefault(); zoom(S.z / 1.2); }
      else if (e.key === '0') { e.preventDefault(); zoom(1); }
    });
  }
  function loadLib() {
    if (lib) return Promise.resolve(lib);
    if (libPromise) return libPromise;
    libPromise = new Promise(function (res, rej) {
      var s = document.createElement('script'); s.src = 'vendor/pdfjs/pdf.min.js';
      s.onload = function () { if (window.pdfjsLib) { window.pdfjsLib.GlobalWorkerOptions.workerSrc = 'vendor/pdfjs/pdf.worker.min.js'; lib = window.pdfjsLib; res(lib); } else rej(new Error('pdfjs missing')); };
      s.onerror = function () { libPromise = null; rej(new Error('pdfjs failed')); };
      document.head.appendChild(s);
    });
    return libPromise;
  }
  function setFallback(url, native) {
    var stage = root.querySelector('.pr-stage'); stage.classList.remove('loading');
    var fb = root.querySelector('.pr-fallback'); fb.hidden = false;
    var old = stage.querySelector('.pr-obj'); if (old) old.remove();
    if (native) {   // the browser's own PDF viewer
      var o = document.createElement('object'); o.className = 'pr-obj'; o.type = 'application/pdf'; o.data = url + '#view=FitH';
      stage.insertBefore(o, fb); root.querySelector('.pr-scroll').hidden = true;
      o.addEventListener('load', function () { fb.hidden = true; });
    }
  }
  function pageNo(n) { return Math.max(1, Math.min(S.n, n)); }
  function goto(n) {
    if (!S || !S.pages) return; n = pageNo(n); var el = S.pages[n - 1].el, sc = root.querySelector('.pr-scroll');
    sc.scrollTo({ top: el.offsetTop - 12, behavior: 'auto' }); setCur(n);
  }
  function setCur(n) {
    S.cur = n; var i = root.querySelector('.pr-pgin'); if (document.activeElement !== i) i.value = n;
    root.querySelector('.pr-pgof').textContent = '/ ' + S.n;
    root.querySelector('.pr-prev').disabled = n <= 1; root.querySelector('.pr-next').disabled = n >= S.n;
  }
  function layout() {                       // size every placeholder for the current zoom; pages draw when they come into view
    var sc = root.querySelector('.pr-scroll'), avail = Math.max(240, sc.clientWidth - 32);
    S.pages.forEach(function (p) {
      var base = avail / p.w, sc2 = base * S.z; p.scale = sc2;
      p.el.style.width = Math.round(p.w * sc2) + 'px'; p.el.style.height = Math.round(p.h * sc2) + 'px'; p.drawn = false; p.token = (p.token || 0) + 1;
      var c = p.el.querySelector('canvas'); if (c) c.remove(); var t = p.el.querySelector('.pr-text'); if (t) t.remove();
    });
    root.querySelector('.pr-zv').textContent = Math.round(S.z * 100) + '%';
    root.querySelector('.pr-zout').disabled = S.z <= 0.5; root.querySelector('.pr-zin').disabled = S.z >= 3;
    S.io && S.io.disconnect();
    S.io = new IntersectionObserver(function (es) { es.forEach(function (e) { if (e.isIntersecting) draw(S.pages[+e.target.dataset.i]); }); }, { root: sc, rootMargin: '900px 0px' });
    S.pages.forEach(function (p) { S.io.observe(p.el); });
  }
  function zoom(z) {
    if (!S || !S.pages) return; z = Math.max(0.5, Math.min(3, z)); if (Math.abs(z - S.z) < 0.001) return;
    var sc = root.querySelector('.pr-scroll'), keep = S.cur; S.z = z; layout(); sc.scrollTop = S.pages[keep - 1].el.offsetTop - 12; setCur(keep);
  }
  function draw(p) {
    if (!p || p.drawn || !S || p.owner !== S.id) return; p.drawn = true; var tok = p.token, id = S.id;
    S.pdf.getPage(p.i + 1).then(function (page) {
      if (S.id !== id || p.token !== tok) return;
      var dpr = Math.min(window.devicePixelRatio || 1, 2), vp = page.getViewport({ scale: p.scale }), c = document.createElement('canvas');
      c.width = Math.floor(vp.width * dpr); c.height = Math.floor(vp.height * dpr); c.style.width = Math.floor(vp.width) + 'px'; c.style.height = Math.floor(vp.height) + 'px';
      p.el.appendChild(c);
      var task = page.render({ canvasContext: c.getContext('2d'), viewport: vp, transform: dpr !== 1 ? [dpr, 0, 0, dpr, 0, 0] : null });
      task.promise.then(function () {
        if (S.id !== id || p.token !== tok || !lib.renderTextLayer) return;
        var tl = document.createElement('div'); tl.className = 'pr-text'; tl.style.setProperty('--scale-factor', vp.scale); tl.style.width = Math.floor(vp.width) + 'px'; tl.style.height = Math.floor(vp.height) + 'px'; p.el.appendChild(tl);
        return page.getTextContent().then(function (tc) { if (S.id === id && p.token === tok) lib.renderTextLayer({ textContentSource: tc, container: tl, viewport: vp, textDivs: [] }); });
      }).catch(function () {});
    });
  }
  function onScroll() {
    var sc = root.querySelector('.pr-scroll'), mid = sc.scrollTop + sc.clientHeight * 0.35, best = 1;
    for (var i = 0; i < S.pages.length; i++) { if (S.pages[i].el.offsetTop - 12 <= mid) best = i + 1; else break; }
    if (best !== S.cur) setCur(best);
  }
  function render(url, id) {
    return loadLib().then(function (L) {
      return L.getDocument({ url: url }).promise.then(function (pdf) {
        if (!S || S.id !== id) { pdf.destroy(); return; }
        S.pdf = pdf; S.n = pdf.numPages; S.pages = [];
        var holder = root.querySelector('.pr-pages'); holder.innerHTML = '';
        var jobs = []; for (var i = 1; i <= S.n; i++) jobs.push(pdf.getPage(i));
        return Promise.all(jobs).then(function (pgs) {
          if (S.id !== id) return;
          pgs.forEach(function (pg, i) {
            var v = pg.getViewport({ scale: 1 }), el = document.createElement('div'); el.className = 'pr-page'; el.dataset.i = i; el.setAttribute('role', 'img'); el.setAttribute('aria-label', 'Page ' + (i + 1));
            holder.appendChild(el); S.pages.push({ el: el, i: i, w: v.width, h: v.height, owner: id });
          });
          layout(); setCur(1); root.querySelector('.pr-stage').classList.remove('loading');
          root.querySelector('.pr-scroll').addEventListener('scroll', onScroll, { passive: true });
          root.querySelector('.pr-scroll').focus();
        });
      });
    });
  }
  var uid = 0;
  function open(url, title, num, from) {
    if (!root) build();
    lastFocus = from || document.activeElement; var id = ++uid;
    if (S && S.pdf) { try { S.pdf.destroy(); } catch (e) {} }
    S = { id: id, url: url, z: 1, cur: 1, n: 1, pages: null, pdf: null, io: null };
    var stage = root.querySelector('.pr-stage'); stage.classList.add('loading');
    root.querySelector('.pr-fallback').hidden = true; var o = stage.querySelector('.pr-obj'); if (o) o.remove();
    root.querySelector('.pr-scroll').hidden = false; root.querySelector('.pr-pages').innerHTML = ''; root.querySelector('.pr-scroll').scrollTop = 0;
    root.querySelector('#pr-title').textContent = title || ''; root.querySelector('#pr-num').textContent = num ? ('Paper ' + num) : '';
    root.querySelector('.pr-open').setAttribute('href', url); var dl = root.querySelector('.pr-dl'); dl.setAttribute('href', url); dl.setAttribute('download', url.split('/').pop());
    root.hidden = false; document.documentElement.classList.add('pr-lock'); root.querySelector('.pr-close').focus();
    render(url, id).catch(function () { if (S && S.id === id) { root.querySelector('.pr-scroll').hidden = true; setFallback(url, true); } });
  }
  function close() {
    if (!root || root.hidden) return; root.hidden = true; document.documentElement.classList.remove('pr-lock');
    if (S) { S.id = -1; S.io && S.io.disconnect(); try { S.pdf && S.pdf.destroy(); } catch (e) {} S.pdf = null; }
    root.querySelector('.pr-pages').innerHTML = ''; var o = root.querySelector('.pr-obj'); if (o) o.remove();
    if (lastFocus && lastFocus.focus) lastFocus.focus();
  }
  window.addEventListener('resize', function () { if (root && !root.hidden && S && S.pages) { var k = S.cur; layout(); setCur(k); } });
  document.addEventListener('click', function (e) {
    var b = e.target.closest && e.target.closest('[data-pdf-view]'); if (!b) return;
    e.preventDefault(); open(b.getAttribute('data-pdf-view'), b.getAttribute('data-pdf-title'), b.getAttribute('data-pdf-num'), b);
  });
  window.paperReader = { open: open, close: close };
})();
