// Case Lab: the server keeps the student's answers and hints and hands them back as a signed token. This file keeps the
// token in localStorage, sends it back on the next visit and derives XP, rank, badges and the passport from the state the
// server returns. A token that was edited is refused by the server, so the stored progress cannot be changed by hand.
window.CL = (function () {
  var KEY = 'sds_caselab_v2', S = { ans: {}, hints: {}, seen: {} };
  try { localStorage.removeItem('sds_caselab_v1'); } catch (e) {}
  function setState(st) { S = st || {}; S.ans = S.ans || {}; S.hints = S.hints || {}; S.seen = S.seen || {}; }
  function send(name, v) { if (window.Shiny) Shiny.setInputValue((window.CL_NS || 'cases') + '-' + name, v, { priority: 'event' }); }
  function meta() { return window.CL_META || { ranks: [], cases: [], designs: [] }; }
  function q(sel, root) { return Array.prototype.slice.call((root || document).querySelectorAll(sel)); }
  function key(c, m, i) { return c + '|' + m + '|' + i; }

  function qdone(c, m, i) { var a = S.ans[key(c, m, i)]; return !!(a && a.ok); }
  function mDone(cs, m) { for (var i = 1; i <= cs.missions[m - 1].nq; i++) if (!qdone(cs.id, m, i)) return false; return true; }
  function cDone(cs) { for (var m = 1; m <= cs.missions.length; m++) if (!mDone(cs, m)) return false; return true; }
  function mCount(cs) { var n = 0; for (var m = 1; m <= cs.missions.length; m++) if (mDone(cs, m)) n++; return n; }
  function qCount(cs) { var n = 0, t = 0; cs.missions.forEach(function (mm, k) { for (var i = 1; i <= mm.nq; i++) { t++; if (qdone(cs.id, k + 1, i)) n++; } }); return [n, t]; }
  function hints(cs) { var n = 0; for (var m = 1; m <= cs.missions.length; m++) if (S.hints[cs.id + '|' + m]) n++; return n; }

  function caseXp(cs) {
    var x = 0;
    cs.missions.forEach(function (mm, k) {
      for (var i = 1; i <= mm.nq; i++) { var a = S.ans[key(cs.id, k + 1, i)]; if (a && a.ok) x += (a.tries === 1 ? 10 : 4); }
      if (mDone(cs, k + 1)) x += mm.xp;
      if (S.hints[cs.id + '|' + (k + 1)]) x -= 5;
    });
    if (cDone(cs)) x += cs.bonus;
    return Math.max(0, x);
  }
  function totalXp() { return meta().cases.reduce(function (s, cs) { return s + caseXp(cs); }, 0); }
  function rank(xp) { var r = meta().ranks, cur = r[0], nxt = null; for (var i = 0; i < r.length; i++) if (xp >= r[i].xp) { cur = r[i]; nxt = r[i + 1] || null; } return { cur: cur, next: nxt }; }
  function passport() {
    var set = {}; meta().cases.forEach(function (cs) { cs.missions.forEach(function (mm, k) { if (mDone(cs, k + 1)) set[mm.design] = 1; }); }); return set;
  }
  function perfectMission() {
    return meta().cases.some(function (cs) { return cs.missions.some(function (mm, k) { if (!mDone(cs, k + 1)) return false; for (var i = 1; i <= mm.nq; i++) if (S.ans[key(cs.id, k + 1, i)].tries !== 1) return false; return true; }); });
  }
  var BADGES = [
    { id: 'first', n: 'First mission', d: 'Complete any mission', ok: function () { return meta().cases.some(function (cs) { return mCount(cs) > 0; }); } },
    { id: 'sharp', n: 'Sharp eye', d: 'A mission with every checkpoint right at the first try', ok: perfectMission },
    { id: 'closed', n: 'Case closed', d: 'Solve a whole case', ok: function () { return meta().cases.some(cDone); } },
    { id: 'lone', n: 'No hints needed', d: 'Solve a case without opening a hint', ok: function () { return meta().cases.some(function (cs) { return cDone(cs) && hints(cs) === 0; }); } },
    { id: 'ise', n: 'Systems engineer', d: 'Solve all three ISE cases', ok: function () { var l = meta().cases.filter(function (c) { return c.dept === 'ise'; }); return l.length > 0 && l.every(cDone); } },
    { id: 'stat', n: 'Statistician', d: 'Solve both Statistics cases', ok: function () { var l = meta().cases.filter(function (c) { return c.dept === 'stat'; }); return l.length > 0 && l.every(cDone); } },
    { id: 'collector', n: 'Design collector', d: 'Stamp eight designs in the passport', ok: function () { return Object.keys(passport()).length >= 8; } },
    { id: 'full', n: 'Full house', d: 'Solve all five cases', ok: function () { return meta().cases.length > 0 && meta().cases.every(cDone); } }
  ];
  function earned() { return BADGES.filter(function (b) { return b.ok(); }).map(function (b) { return b.id; }); }

  function toast(msg, kind) {
    var t = document.getElementById('cl-toast');
    if (!t) { t = document.createElement('div'); t.id = 'cl-toast'; t.setAttribute('role', 'status'); document.body.appendChild(t); }
    t.className = 'show ' + (kind || ''); t.textContent = msg;
    clearTimeout(t._h); t._h = setTimeout(function () { t.className = ''; }, 3600);
  }
  function confetti(n) {
    if (window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches) return;
    var colors = ['#DAC961', '#008540', '#003E51', '#AA8A00', '#7FD3A6'], box = document.createElement('div'); box.className = 'cl-confetti'; box.setAttribute('aria-hidden', 'true');
    for (var i = 0; i < n; i++) { var s = document.createElement('i'); s.style.left = Math.random() * 100 + '%'; s.style.background = colors[i % colors.length]; s.style.animationDelay = Math.random() * 0.4 + 's'; s.style.transform = 'rotate(' + Math.random() * 360 + 'deg)'; box.appendChild(s); }
    document.body.appendChild(box); setTimeout(function () { box.remove(); }, 2600);
  }

  function unlock(c, m) { send('seen', { c: c, m: m, t: Math.random() }); }
  function paint() {
    var M = meta(), xp = totalXp(), r = rank(xp);
    var set = function (id, txt) { var e = document.getElementById(id); if (e) e.textContent = txt; };
    set('cl-rank-name', r.cur.name); set('cl-xp', xp + ' XP');
    set('cl-next', r.next ? (r.next.xp - xp) + ' XP to ' + r.next.name : 'Top rank reached');
    var fill = document.getElementById('cl-xp-fill'); if (fill) fill.style.width = (r.next ? Math.min(100, (xp - r.cur.xp) / (r.next.xp - r.cur.xp) * 100) : 100) + '%';
    var nc = M.cases.filter(cDone).length, nm = M.cases.reduce(function (s, c) { return s + mCount(c); }, 0), pp = passport(), eb = earned();
    set('cl-s-cases', nc + ' of ' + M.cases.length); set('cl-s-missions', nm); set('cl-s-designs', Object.keys(pp).length + ' of ' + M.designs.length); set('cl-s-badges', eb.length + ' of ' + BADGES.length);
    var st = document.getElementById('cl-stamps');
    if (st) { st.innerHTML = ''; M.designs.forEach(function (d) { var s = document.createElement('span'); s.className = 'cl-stamp' + (pp[d] ? ' on' : ''); s.textContent = d; st.appendChild(s); }); }
    set('cl-pp-count', Object.keys(pp).length + ' / ' + M.designs.length);
    var bd = document.getElementById('cl-badges');
    if (bd) { bd.innerHTML = ''; BADGES.forEach(function (b) { var on = eb.indexOf(b.id) >= 0, e = document.createElement('div'); e.className = 'cl-badge' + (on ? ' on' : ''); e.innerHTML = '<div class="cl-bi">' + (on ? '★' : '•') + '</div><div><b></b><span></span></div>'; e.querySelector('b').textContent = b.n; e.querySelector('span').textContent = b.d; bd.appendChild(e); }); }
    var cta = document.getElementById('cl-cta'); if (cta) { var anyStarted = M.cases.some(function (c) { return qCount(c)[0] > 0; }); cta.textContent = nc === M.cases.length ? 'Replay a case' : (anyStarted ? 'Continue your campaign' : 'Start your first case'); }
    M.cases.forEach(function (cs) {
      var qc = qCount(cs), pct = qc[1] ? qc[0] / qc[1] * 100 : 0;
      q('[data-fill="' + cs.id + '"]').forEach(function (e) { e.style.width = pct + '%'; });
      q('[data-case-fill="' + cs.id + '"]').forEach(function (e) { e.style.width = pct + '%'; });
      q('[data-go="' + cs.id + '"]').forEach(function (e) { e.textContent = cDone(cs) ? 'Solved · replay' : (qc[0] ? 'Continue (' + mCount(cs) + '/' + cs.missions.length + ')' : 'Start case'); });
      q('.cl-card[data-case="' + cs.id + '"]').forEach(function (e) { e.classList.toggle('solved', cDone(cs)); });
      var cx = document.getElementById('cl-case-xp'); if (cx && document.querySelector('[data-case-fill="' + cs.id + '"]')) cx.textContent = caseXp(cs) + ' XP earned';
      q('[data-debrief="' + cs.id + '"]').forEach(function (e) { e.classList.toggle('open', cDone(cs)); });
      var vx = document.getElementById('cl-vic-xp'); if (vx && cDone(cs) && document.querySelector('[data-debrief="' + cs.id + '"]')) vx.textContent = 'You earned ' + caseXp(cs) + ' XP on this case' + (hints(cs) ? '' : ' without a single hint') + '.';
      cs.missions.forEach(function (mm, k) {
        var m = k + 1, done = mDone(cs, m), id = cs.id + '|' + m;
        q('[data-st="' + id + '"]').forEach(function (e) { e.className = 'cl-step-st' + (done ? ' done' : ''); e.textContent = done ? '✓' : ''; });
        q('[data-reading="' + id + '"]').forEach(function (e) { e.classList.toggle('open', done); });
        q('[data-qprog="' + id + '"]').forEach(function (e) { var n = 0; for (var i = 1; i <= mm.nq; i++) if (qdone(cs.id, m, i)) n++; e.textContent = n + ' / ' + mm.nq; });
        var gate = document.querySelector('[data-gate="' + id + '"]');
        if (gate) { var any = false; for (var g = 1; g <= mm.nq; g++) if (S.ans[key(cs.id, m, g)]) any = true; gate.classList.toggle('gated', !(S.seen[id] || any)); }
        var hb = document.querySelector('[data-hint="' + id + '"]'), ht = document.querySelector('[data-hint-text="' + id + '"]');
        if (hb && ht) { var used = !!S.hints[id]; ht.hidden = !used; hb.disabled = used; hb.lastChild.textContent = used ? 'Hint shown' : 'Show a hint (−5 XP)'; }
        for (var i = 1; i <= mm.nq; i++) {
          var box = document.querySelector('[data-q="' + key(cs.id, m, i) + '"]'); if (!box) continue; var a = S.ans[key(cs.id, m, i)] || {};
          q('.cl-opt', box).forEach(function (o) {
            var oi = +o.getAttribute('data-o'); o.classList.remove('ok', 'bad'); o.disabled = !!a.ok;
            if (a.ok && oi === a.choice) o.classList.add('ok'); else if ((a.wrong || []).indexOf(oi) >= 0) o.classList.add('bad');
          });
          var w = box.querySelector('.cl-why'); if (w) { w.textContent = a.ok ? (a.why || '') : ((a.wrong || []).length ? 'Not quite: look at the results again and try another answer.' : ''); w.className = 'cl-why' + (a.ok ? ' ok' : ((a.wrong || []).length ? ' bad' : '')); }
        }
      });
    });
  }

  function answer(c, m, i, choice) {
    if (qdone(c, m, i) || !window.Shiny) return;
    Shiny.setInputValue((window.CL_NS || 'cases') + '-answer', { c: c, m: m, q: i, choice: choice, t: Math.random() }, { priority: 'event' });
  }
  function onState(r) {
    var before = { mission: false, cs: false, badges: earned() };
    var cs = r.c ? meta().cases.filter(function (x) { return x.id === r.c; })[0] : null;
    if (cs) { before.mission = mDone(cs, +r.m); before.cs = cDone(cs); }
    setState(r.state);
    try { localStorage.setItem(KEY, r.token); } catch (e) {}
    paint();
    if (!cs) return;
    var a = S.ans[key(r.c, r.m, r.q)] || {};
    if (r.ok) {
      var xp = a.tries === 1 ? '+10 XP' : '+4 XP';
      if (!before.mission && mDone(cs, +r.m)) { toast('Mission complete! +' + cs.missions[r.m - 1].xp + ' XP bonus. The expert reading is unlocked.', 'gold'); confetti(40); }
      else toast('Correct ' + xp, 'ok');
      if (!before.cs && cDone(cs)) { setTimeout(function () { toast('Case solved! +' + cs.bonus + ' XP bonus and the debrief is open.', 'gold'); confetti(90); }, 900); }
      var now = earned(); now.filter(function (b) { return before.badges.indexOf(b) < 0; }).forEach(function (b, n) { var bb = BADGES.filter(function (x) { return x.id === b; })[0]; setTimeout(function () { toast('Badge earned: ' + bb.n, 'gold'); }, 1800 + n * 1200); });
    } else toast('Not quite. Check the results and try again.', 'bad');
  }
  function hint(c, m) { if (S.hints[c + '|' + m]) return; send('hint', { c: c, m: m, t: Math.random() }); }
  function filter(f) {
    q('.cl-chipbtn').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-f') === f); });
    q('.cl-card').forEach(function (c) { c.style.display = (f === 'all' || c.getAttribute('data-dept') === f) ? '' : 'none'; });
  }
  function startNext() {
    var cs = meta().cases.filter(function (c) { return !cDone(c); })[0] || meta().cases[0];
    if (cs && window.Shiny) Shiny.setInputValue((window.CL_NS || 'cases') + '-pick', cs.id, { priority: 'event' });
  }
  function resetAll() {
    if (!window.confirm('Reset your Case Lab progress (XP, rank, badges and the passport) on this browser?')) return;
    send('reset', Math.random()); toast('Progress reset.', '');
  }

  function init() {
    if (window.Shiny) {
      Shiny.addCustomMessageHandler('cl_state', onState);
      Shiny.addCustomMessageHandler('cl_paint', function (m) { setTimeout(paint, 80); });
      var tok = ''; try { tok = localStorage.getItem(KEY) || ''; } catch (e) {}
      send('restore', { tok: tok, t: Math.random() });
    }
    $(document).on('shiny:value', function (e) { if (/(^|-)cases-(cards|detail)$/.test(e.name || '')) setTimeout(paint, 30); });
    paint();
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', init); else document.addEventListener('DOMContentLoaded', init);
  return { unlock: unlock, answer: answer, hint: hint, filter: filter, startNext: startNext, resetAll: resetAll, paint: paint };
})();
