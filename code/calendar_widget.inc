<!-- Calendrier visuel des publications (générique), sur le modèle de data/insee/calendrier.qmd.
     Inséré par calendar_widget() (code/calendar_widget.R), qui fournit :
       <div id="fg-cal" class="fg-cal"></div>
       <script type="application/json" id="fg-cal-data">{...}</script>
     Données : lang ("fr" | "en"), maj, repli, tz, back (mois d'historique), noun ([sing, plur]),
       types   : [{k, label, short, color}]
       phares  : [{l: libellé, m: motif (regexp, insensible à la casse), u: lien facultatif}]
       events  : [{d: "AAAA-MM-JJ", h: "10:00" ou "8h45", t: titre, f: info-bulle, c: étiquette, k: type, u: lien}]
       notes, undated : [{t, f, c, k, u}], src : {label, url}, srcnote, ics : {name, prefix, prodid}
       ahead  : nombre maximal de mois affichés après le mois en cours (facultatif)
       agenda : nombre de jours de l'agenda affichés d'emblée, le reste derrière un bouton (facultatif)
     « Aujourd'hui », la prochaine publication et les comptes à rebours sont calculés dans le navigateur. -->
<style>
.fg-cal { --acc:#257de0; --ink:#2c3e50; --muted:#7b8a8b; --line:#e3e8ee; margin:.5rem 0 1.5rem; font-size:.9rem; color:var(--ink); }
.fg-cal a { text-decoration:none; }
.fg-cal a:hover { text-decoration:underline; }
.fg-cal .ic-top { display:flex; gap:1.1rem; flex-wrap:wrap; margin-bottom:1.1rem; }
.fg-cal .ic-card { flex:1 1 320px; border:1px solid var(--line); border-left:6px solid var(--accent, var(--acc)); border-radius:8px; padding:.85rem 1.05rem; background:#fff; }
.fg-cal .ic-card .lbl { font-size:.72rem; text-transform:uppercase; letter-spacing:.06em; color:var(--muted); font-weight:600; }
.fg-cal .ic-next { display:flex; gap:1rem; align-items:flex-start; }
.fg-cal .ic-leaf { width:88px; flex:none; border-radius:8px; overflow:hidden; text-align:center; box-shadow:0 1px 3px rgba(0,0,0,.15); background:#fff; }
.fg-cal .ic-leaf .m { background:var(--accent, var(--acc)); color:#fff; font-weight:700; letter-spacing:.08em; font-size:.72rem; padding:.2rem 0; text-transform:uppercase; }
.fg-cal .ic-leaf .d { font-size:1.6rem; font-weight:700; line-height:1.1; padding:.3rem 0 .05rem; }
.fg-cal .ic-leaf .w { font-size:.7rem; color:var(--muted); padding-bottom:.3rem; }
.fg-cal .ic-cd { font-size:1.25rem; font-weight:700; color:var(--accent, var(--acc)); line-height:1.25; margin:.05rem 0 .3rem; }
.fg-cal .ic-mini { list-style:none; margin:0; padding:0; }
.fg-cal .ic-mini li { margin:.12rem 0; line-height:1.3; }
.fg-cal .ic-mini .tm { display:inline-block; min-width:2.9rem; color:var(--muted); font-variant-numeric:tabular-nums; }
.fg-cal .ic-more { color:var(--muted); font-size:.82rem; margin-top:.2rem; }
.fg-cal .ic-keys { width:100%; border-collapse:collapse; margin-top:.35rem; }
.fg-cal .ic-keys td { padding:.22rem 0; border-top:1px solid #f0f2f5; vertical-align:baseline; }
.fg-cal .ic-keys tr:first-child td { border-top:0; }
.fg-cal .ic-keys .q { text-align:right; white-space:nowrap; font-variant-numeric:tabular-nums; }
.fg-cal .ic-keys .q b { color:var(--acc); }
.fg-cal .ic-keys .q.old { color:var(--muted); font-size:.82rem; }
.fg-cal .ic-legend { display:flex; gap:.5rem; flex-wrap:wrap; align-items:center; margin:.2rem 0 .7rem; font-size:.8rem; color:var(--muted); }
.fg-cal .ic-chip { border:1px solid var(--line); border-radius:999px; padding:.18rem .65rem; background:#fff; cursor:pointer; color:var(--ink); font-size:.8rem; line-height:1.3; }
.fg-cal .ic-chip i { display:inline-block; width:.7rem; height:.7rem; border-radius:50%; margin-right:.35rem; vertical-align:-1px; }
.fg-cal .ic-chip.off { opacity:.4; text-decoration:line-through; }
.fg-cal .ic-today-key { display:inline-block; width:.8rem; height:.8rem; border-radius:3px; outline:2px solid #e74c3c; outline-offset:-2px; vertical-align:-2px; margin-right:.3rem; }
.fg-cal .ic-months { display:grid; grid-template-columns:repeat(auto-fill,minmax(185px,1fr)); gap:.75rem; }
.fg-cal .ic-month { border:1px solid var(--line); border-radius:8px; padding:.5rem .55rem .55rem; background:#fff; }
.fg-cal .ic-month.cur { border-color:var(--acc); box-shadow:0 0 0 1px var(--acc); }
.fg-cal .ic-month h6 { margin:0 0 .35rem; font-size:.85rem; font-weight:700; text-align:center; text-transform:capitalize; color:var(--ink); }
.fg-cal .ic-grid { display:grid; grid-template-columns:repeat(7,1fr); gap:3px; }
.fg-cal .ic-grid .h { text-align:center; font-size:.68rem; color:var(--muted); font-weight:600; padding-bottom:.1rem; }
.fg-cal .ic-day { min-height:2.6rem; border-radius:5px; background:#f7f9fb; padding:.15rem .22rem .2rem; font-size:.7rem; line-height:1.1;
  font-variant-numeric:tabular-nums; border:0; text-align:left; color:var(--ink); font-family:inherit;
  display:flex; flex-direction:column; justify-content:space-between; align-items:stretch; }
.fg-cal .ic-day.we { background:transparent; color:#b6bfc8; }
.fg-cal .ic-day.has { background:#eef4fc; cursor:pointer; font-weight:600; }
.fg-cal .ic-day.has:hover { background:#dce9f9; }
.fg-cal .ic-day.past { opacity:.6; }
.fg-cal .ic-day.past.has { background:#f3f5f8; }
.fg-cal .ic-day.today { outline:2px solid #e74c3c; outline-offset:-2px; opacity:1; }
.fg-cal .ic-day.sel { box-shadow:0 0 0 2px var(--ink) inset; opacity:1; }
.fg-cal .ic-dots { display:flex; flex-wrap:wrap; gap:2px; margin-top:.15rem; }
.fg-cal .ic-dots i { width:5px; height:5px; border-radius:50%; display:block; }
.fg-cal .ic-dots b { font-size:.58rem; line-height:6px; color:var(--muted); font-weight:600; }
.fg-cal .ic-detail { margin:1rem 0 0; border:1px solid var(--line); border-radius:8px; padding:.75rem 1rem; background:#fbfcfd; }
.fg-cal .ic-detail h5, .fg-cal .ic-agenda h5 { margin:0 0 .4rem; font-size:.95rem; font-weight:700; }
.fg-cal .ic-detail h5 span, .fg-cal .ic-agenda h5 span { font-weight:400; color:var(--muted); font-size:.85rem; }
.fg-cal .ic-row { display:grid; grid-template-columns:3.2rem 8.6rem 1fr auto; gap:.55rem; align-items:baseline; padding:.32rem 0; border-top:1px solid #eef1f4; }
.fg-cal .ic-row:first-of-type { border-top:0; }
.fg-cal .ic-row .tm { color:var(--muted); font-variant-numeric:tabular-nums; }
.fg-cal .ic-logo { height:1.05em; width:1.05em; object-fit:contain; vertical-align:-.18em; margin-right:.3em; }
.fg-cal .ic-tag.ic-tag-logo { background:#fff !important; color:var(--c); box-shadow:inset 0 0 0 1px var(--c); }
.fg-cal .ic-tag { font-size:.7rem; font-weight:600; border-radius:4px; padding:.05rem .4rem; color:#fff; white-space:nowrap; justify-self:start;
  max-width:8.6rem; overflow:hidden; text-overflow:ellipsis; }
.fg-cal .ic-coll { font-size:.72rem; color:var(--muted); border:1px solid #cfd6dd; border-radius:4px; padding:0 .3rem; margin-left:.35rem; white-space:nowrap; }
.fg-cal .ic-go { font-size:.8rem; white-space:nowrap; }
.fg-cal .ic-agenda { margin-top:1.4rem; }
.fg-cal .ic-dayblock { margin:0 0 .9rem; }
.fg-cal .ic-dayblock.is-today h5::after { content:var(--today-label); margin-left:.5rem; font-size:.7rem; font-weight:700; color:#fff;
  background:#e74c3c; border-radius:4px; padding:.05rem .35rem; vertical-align:2px; }
.fg-cal .ic-note { color:var(--muted); font-style:italic; margin:.2rem 0 .8rem; }
.fg-cal .ic-actions { display:flex; gap:.8rem; flex-wrap:wrap; align-items:center; margin:.2rem 0 .8rem; font-size:.85rem; }
.fg-cal .ic-btn { display:inline-block; border:1px solid var(--acc); color:var(--acc); border-radius:6px; padding:.25rem .7rem; font-weight:600; }
.fg-cal .ic-btn:hover { background:var(--acc); color:#fff; text-decoration:none; }
.fg-cal .ic-src { color:var(--muted); font-size:.8rem; }
/* Aucune heure connue (BdF, Eurostat) : pas de colonne horaire */
.fg-cal.noh .ic-row { grid-template-columns:8.6rem 1fr auto; }
.fg-cal.noh .ic-row .tm, .fg-cal.noh .ic-mini .tm { display:none; }
@media (max-width: 640px) {
  .fg-cal .ic-row { grid-template-columns:2.8rem 1fr; }
  .fg-cal .ic-row .ic-tag { grid-column:2; grid-row:1; }
  .fg-cal .ic-row .ic-t { grid-column:1 / span 2; }
  .fg-cal .ic-row .ic-go { grid-column:1 / span 2; }
}
</style>
<script>
(function () {
  var root = document.getElementById("fg-cal");
  var raw = document.getElementById("fg-cal-data");
  if (!root || !raw) return;
  var data = JSON.parse(raw.textContent);
  var EN = data.lang === "en";
  var L = EN ? {
    MOIS: ["January","February","March","April","May","June","July","August","September","October","November","December"],
    MC: ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"],
    JOURS: ["Sunday","Monday","Tuesday","Wednesday","Thursday","Friday","Saturday"],
    H: ["M","T","W","T","F","S","S"], next: "Next releases", keys: "Headline indicators", none: "No release announced yet.",
    from: "from", others: function (n) { return "and " + n + " more that day"; }, then: "Then", today: "today", tomorrow: "tomorrow",
    yesterday: "yesterday", in_: function (n) { return "in " + n + " days"; }, ago: function (n) { return n + " days ago"; },
    published: "released on", click: "Click on a day for details.", todayKey: "Today", upcoming: "Upcoming releases",
    add: "＋ Add to my calendar (.ics)", announced: function (n, w) { return n + " " + w + " announced"; }, undated: "Date not set",
    data: "Data →", updated: "Calendar retrieved on", unreachable: function (m) { return "the source could not be reached on " + m + ": upcoming dates come from earlier downloads"; },
    source: "Source", noun: ["release", "releases"],
    all: function (n) { return "Show all " + n + " upcoming releases"; }, less: "Show fewer",
    later: function (n, m) { return n + " more announced up to " + m + " (see the agenda)."; }
  } : {
    MOIS: ["janvier","février","mars","avril","mai","juin","juillet","août","septembre","octobre","novembre","décembre"],
    MC: ["janv.","févr.","mars","avr.","mai","juin","juil.","août","sept.","oct.","nov.","déc."],
    JOURS: ["dimanche","lundi","mardi","mercredi","jeudi","vendredi","samedi"],
    H: ["L","M","M","J","V","S","D"], next: "Prochaines publications", keys: "Indicateurs phares", none: "Aucune publication annoncée pour l'instant.",
    from: "dès", others: function (n) { return "et " + n + " autre" + (n > 1 ? "s" : "") + " ce jour-là"; }, then: "Ensuite", today: "aujourd'hui",
    tomorrow: "demain", yesterday: "hier", in_: function (n) { return "dans " + n + " jours"; }, ago: function (n) { return "il y a " + n + " jours"; },
    published: "publié le", click: "Cliquer sur un jour pour le détail.", todayKey: "Aujourd'hui", upcoming: "Publications à venir",
    add: "＋ Ajouter à mon agenda (.ics)", announced: function (n, w) { return n + " " + w + " annoncée" + (n > 1 ? "s" : ""); }, undated: "Date non précisée",
    data: "Données →", updated: "Calendrier relevé le", unreachable: function (m) { return "la source était injoignable lors de la mise à jour du " + m + " : les dates à venir sont reprises des relevés précédents"; },
    source: "Source", noun: ["publication", "publications"],
    all: function (n) { return "Afficher les " + n + " publications à venir"; }, less: "Afficher moins",
    later: function (n, m) { return n + " autres annoncées jusqu'en " + m + " (voir l'agenda)."; }
  };
  var NOUN = data.noun || L.noun, COLON = EN ? ": " : " : ";
  function nb(n) { return n + " " + (n > 1 ? NOUN[1] : NOUN[0]); }
  root.style.setProperty("--today-label", JSON.stringify(L.today));
  var TYPES = {}, ORDRE = [];
  (data.types || []).forEach(function (t) { TYPES[t.k] = t; ORDRE.push(t.k); });
  function col(k) { return (TYPES[k] && TYPES[k].color) || "#257de0"; }
  if (ORDRE.length) root.style.setProperty("--acc", col(ORDRE[0]));
  var LIENS = (data.liens || []).map(function (l) { try { return [new RegExp(l.m, "i"), l.u]; } catch (e) { return null; } }).filter(Boolean);
  var PHARES = (data.phares || []).map(function (p) { try { return { l: p.l, re: new RegExp(p.m, "i"), u: p.u || "" }; } catch (e) { return null; } }).filter(Boolean);
  function norm(t) { return String(t).toLowerCase().replace(/[’`]/g, "'").replace(/[–—]/g, "-").replace(/\s+/g, " ").trim(); }
  var DAY = 864e5;
  function parse(s) { var p = s.split("-"); return new Date(+p[0], +p[1] - 1, +p[2]); }
  function key(d) { return d.getFullYear() + "-" + ("0" + (d.getMonth() + 1)).slice(-2) + "-" + ("0" + d.getDate()).slice(-2); }
  function fmt(d) { return L.JOURS[d.getDay()] + " " + (!EN && d.getDate() === 1 ? "1er" : d.getDate()) + " " + L.MOIS[d.getMonth()]; }
  function court(d) { return L.JOURS[d.getDay()].slice(0, 3) + (EN ? " " : ". ") + d.getDate() + " " + L.MC[d.getMonth()]; }
  function cap(s) { return s.replace(/^./, function (x) { return x.toUpperCase(); }); }
  function esc(s) { return String(s == null ? "" : s).replace(/[&<>"]/g, function (c) { return {"&":"&amp;","<":"&lt;",">":"&gt;","\"":"&quot;"}[c]; }); }
  function dans(d) { var n = Math.round((d - today) / DAY);
    return n > 1 ? L.in_(n) : n === 1 ? L.tomorrow : n === 0 ? L.today : n === -1 ? L.yesterday : L.ago(-n); }
  function minutes(h) { var m = /^(\d{1,2})[h:](\d{2})?$/.exec(h || ""); return m ? +m[1] * 60 + +(m[2] || 0) : 9999; }
  function lien(e) { if (e.u) return e.u; var n = norm(e.t); for (var i = 0; i < LIENS.length; i++) if (LIENS[i][0].test(n)) return LIENS[i][1]; return ""; }

  var now = new Date(), today = new Date(now.getFullYear(), now.getMonth(), now.getDate());
  var nowMin = now.getHours() * 60 + now.getMinutes();
  var ev = (data.events || []).map(function (e) {
    var o = {}; for (var k in e) o[k] = e[k];
    o.date = parse(e.d); o.min = minutes(e.h); o.u = lien(e); return o;
  }).sort(function (a, b) { return a.date - b.date || a.min - b.min || (ORDRE.indexOf(a.k) - ORDRE.indexOf(b.k)); });
  if (!ev.length) return;
  if (!ev.some(function (e) { return e.h; })) root.classList.add("noh");
  var hidden = {}, sel = null, tout = false;
  function aVenir(e) { return e.date > today || (+e.date === +today && (e.min === 9999 || e.min >= nowMin)); }
  function visibles() { return ev.filter(function (e) { return !hidden[e.k]; }); }
  function parJour(list) { var m = {}; list.forEach(function (e) { (m[e.d] = m[e.d] || []).push(e); }); return m; }
  function titre(e) {
    return '<span class="ic-t"' + (e.f ? ' title="' + esc(e.f) + '"' : '') + '>' + esc(e.t) +
      (e.c ? '<span class="ic-coll">' + esc(e.c) + '</span>' : '') + '</span>';
  }
  function logo(k) { var t = TYPES[k]; return t && t.logo ? '<img class="ic-logo" src="' + esc(t.logo) + '" alt="">' : ''; }
  function tag(k) {
    var t = TYPES[k] || { short: k };
    if (t.logo) return '<span class="ic-tag ic-tag-logo" style="--c:' + col(k) + '" title="' + esc(t.label || t.short) + '">' + logo(k) + esc(t.short || t.label) + '</span>';
    return '<span class="ic-tag" style="background:' + col(k) + '" title="' + esc(t.label || t.short) + '">' + esc(t.short || t.label) + '</span>';
  }
  function ligne(e) {
    return '<div class="ic-row"><span class="tm">' + esc(e.h || "") + '</span>' + tag(e.k) + titre(e) +
      (e.u ? '<a class="ic-go" href="' + esc(e.u) + '">' + L.data + '</a>' : '<span></span>') + '</div>';
  }
  function hash(t) { var h = 0; for (var i = 0; i < t.length; i++) h = (h * 31 + t.charCodeAt(i)) | 0; return (h >>> 0).toString(36); }
  function ics(list) {
    var I = data.ics || {}, tz = data.tz || "Europe/Paris";
    var stamp = now.toISOString().replace(/[-:]/g, "").replace(/\.\d+/, "");
    var out = ["BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//fgeerolf.com//" + (I.prodid || "Calendar") + "//" + (EN ? "EN" : "FR"), "CALSCALE:GREGORIAN"];
    list.forEach(function (e) {
      var d = e.d.replace(/-/g, ""), h = e.min < 9999 ? ("0" + Math.floor(e.min / 60)).slice(-2) + ("0" + e.min % 60).slice(-2) + "00" : null;
      var txt = ((I.prefix ? I.prefix + " · " : "") + e.t + (e.c ? " (" + e.c + ")" : "")).replace(/([,;\\])/g, "\\$1");
      out.push("BEGIN:VEVENT", "UID:" + (I.uid || "cal") + "-" + d + "-" + hash(e.t) + "@fgeerolf.com", "DTSTAMP:" + stamp,
        h ? "DTSTART;TZID=" + tz + ":" + d + "T" + h : "DTSTART;VALUE=DATE:" + d,
        h ? "DURATION:PT30M" : "DURATION:P1D", "SUMMARY:" + txt);
      if (data.src && data.src.url) out.push("URL:" + data.src.url);
      out.push("END:VEVENT");
    });
    out.push("END:VCALENDAR");
    return "data:text/calendar;charset=utf-8," + encodeURIComponent(out.join("\r\n"));
  }

  function render() {
    var vis = visibles(), jours = parJour(vis);
    var avenir = vis.filter(function (e) { return e.date >= today; });
    var prochaines = vis.filter(aVenir);
    var html = '<div class="ic-top">';

    // 1. Cartes : prochaine journée de publication + indicateurs phares
    if (prochaines.length) {
      var n = prochaines[0], jour = jours[n.d].filter(function (e) { return prochaines.indexOf(e) >= 0; });
      html += '<div class="ic-card" style="--accent:' + col(n.k) + '"><div class="ic-next">' +
        '<div class="ic-leaf"><div class="m">' + L.MC[n.date.getMonth()] + '</div><div class="d">' + n.date.getDate() +
        '</div><div class="w">' + L.JOURS[n.date.getDay()] + '</div></div><div>' +
        '<div class="lbl">' + L.next + '</div>' +
        '<div class="ic-cd">' + dans(n.date) + (n.h ? " · " + L.from + " " + esc(n.h) : "") + '</div><ul class="ic-mini">' +
        jour.slice(0, 5).map(function (e) {
          return '<li><span class="tm">' + esc(e.h || "") + '</span>' + (e.u ? '<a href="' + esc(e.u) + '">' + esc(e.t) + '</a>' : esc(e.t)) + '</li>';
        }).join("") + '</ul>' +
        (jour.length > 5 ? '<div class="ic-more">' + L.others(jour.length - 5) + '</div>' : '') +
        (function () {
          var ap = prochaines.filter(function (e) { return e.d !== n.d; });
          if (!ap.length) return '';
          return '<div class="ic-more">' + L.then + COLON + fmt(ap[0].date) + ' (' + dans(ap[0].date) + '), ' + nb(jours[ap[0].d].length) + '</div>';
        })() +
        '</div></div></div>';
    } else {
      html += '<div class="ic-card"><div class="lbl">' + L.next + '</div><p class="ic-note">' + L.none + '</p></div>';
    }
    var rows = PHARES.map(function (p) {
      var m = ev.filter(function (e) { return p.re.test(e.t); });
      if (!m.length) return "";
      var up = m.filter(aVenir)[0];
      var last = m.filter(function (e) { return !aVenir(e); }).pop();
      var x = up || last, u = p.u || x.u;
      var nom = u ? '<a href="' + esc(u) + '">' + esc(p.l) + '</a>' : esc(p.l);
      return '<tr><td>' + nom + '</td>' + (up
        ? '<td class="q"><b>' + court(up.date) + '</b>' + (up.h ? ', ' + esc(up.h) : '') + '</td>'
        : '<td class="q old">' + L.published + ' ' + court(last.date) + '</td>') + '</tr>';
    }).join("");
    if (rows) html += '<div class="ic-card" style="--accent:var(--ink)"><div class="lbl">' + L.keys + '</div><' + 'table class="ic-keys">' + rows + '</' + 'table></div>';
    html += '</div>';

    // 2. Légende cliquable (filtre par type)
    html += '<div class="ic-legend">';
    ORDRE.forEach(function (k) {
      if (!ev.some(function (e) { return e.k === k; })) return;
      html += '<button type="button" class="ic-chip' + (hidden[k] ? ' off' : '') + '" data-k="' + esc(k) + '"><i style="background:' + col(k) + '"></i>' + logo(k) + esc(TYPES[k].label) + '</button>';
    });
    html += '<span><span class="ic-today-key"></span>' + L.todayKey + '</span><span>' + L.click + '</span></div>';

    // 3. Mois : historique limité (data.back mois), puis les mois annoncés
    var f = ev[0].date, l = ev[ev.length - 1].date;
    var back = data.back == null ? 3 : data.back;
    var debut = new Date(today.getFullYear(), today.getMonth() - back, 1);
    if (f > debut) debut = new Date(f.getFullYear(), f.getMonth(), 1);
    if (l < today) l = today;
    var lmax = null;
    if (data.ahead != null) { var cap_ = new Date(today.getFullYear(), today.getMonth() + data.ahead + 1, 0); if (l > cap_) { lmax = l; l = cap_; } }
    var nm = (l.getFullYear() - debut.getFullYear()) * 12 + l.getMonth() - debut.getMonth() + 1;
    if (!sel) sel = avenir.length ? avenir[0].d : ev[ev.length - 1].d;
    html += '<div class="ic-months">';
    for (var i = 0; i < nm; i++) {
      var first = new Date(debut.getFullYear(), debut.getMonth() + i, 1);
      var nd = new Date(first.getFullYear(), first.getMonth() + 1, 0).getDate();
      var lead = (first.getDay() + 6) % 7;
      var cur = first.getFullYear() === today.getFullYear() && first.getMonth() === today.getMonth();
      var g = '<div class="ic-grid">' + L.H.map(function (h) { return '<span class="h">' + h + '</span>'; }).join("");
      for (var b = 0; b < lead; b++) g += '<span></span>';
      for (var dd = 1; dd <= nd; dd++) {
        var d = new Date(first.getFullYear(), first.getMonth(), dd), k = key(d), es = jours[k];
        var c = "ic-day";
        if (d.getDay() === 0 || d.getDay() === 6) c += " we";
        if (d < today) c += " past";
        if (+d === +today) c += " today";
        if (es) c += " has";
        if (es && k === sel) c += " sel";
        var dots = "";
        if (es) dots = '<span class="ic-dots">' + es.slice(0, 8).map(function (e) { return '<i style="background:' + col(e.k) + '"></i>'; }).join("") +
            (es.length > 8 ? '<b>+' + (es.length - 8) + '</b>' : '') + '</span>';
        var tip = es ? fmt(d) + " : " + nb(es.length) : (+d === +today ? L.todayKey : "");
        g += es ? '<button type="button" class="' + c + '" data-d="' + k + '" title="' + esc(tip) + '">' + dd + dots + '</button>'
                : '<span class="' + c + '"' + (tip ? ' title="' + esc(tip) + '"' : '') + '>' + dd + '</span>';
      }
      html += '<div class="ic-month' + (cur ? ' cur' : '') + '"><h6>' + L.MOIS[first.getMonth()] + ' ' + first.getFullYear() + '</h6>' + g + '</div></div>';
    }
    html += '</div>';
    if (lmax) {
      var apres = vis.filter(function (e) { return e.date > l; }).length;
      if (apres) html += '<p class="ic-note">' + L.later(apres, L.MOIS[lmax.getMonth()] + ' ' + lmax.getFullYear()) + '</p>';
    }

    // 4. Détail du jour sélectionné
    var sj = jours[sel];
    if (sj) {
      var sd = parse(sel);
      html += '<div class="ic-detail"><h5>' + cap(fmt(sd)) + ' ' + sd.getFullYear() +
        ' <span>· ' + dans(sd) + ' · ' + nb(sj.length) + '</span></h5>' + sj.map(ligne).join("") + '</div>';
    }

    // 5. Agenda des publications à venir
    html += '<div class="ic-agenda"><h4>' + L.upcoming + '</h4>';
    if (avenir.length) {
      html += '<div class="ic-actions"><a class="ic-btn" download="' + esc((data.ics && data.ics.name) || "calendar") + '.ics" href="' + ics(avenir) + '">' + L.add + '</a>' +
        '<span class="ic-src">' + L.announced(avenir.length, avenir.length > 1 ? NOUN[1] : NOUN[0]) + '</span></div>';
      var vus = {}, limite = (data.agenda && !tout) ? new Date(today.getTime() + data.agenda * DAY) : null;
      var montres = limite ? avenir.filter(function (e) { return e.date <= limite; }) : avenir;
      montres.forEach(function (e) {
        if (vus[e.d]) return; vus[e.d] = 1;
        var isT = +e.date === +today;
        html += '<div class="ic-dayblock' + (isT ? ' is-today' : '') + '"><h5>' + cap(fmt(e.date)) + (isT ? '' : ' <span>· ' + dans(e.date) + '</span>') + '</h5>' +
          jours[e.d].map(ligne).join("") + '</div>';
      });
      if (data.agenda && (tout || montres.length < avenir.length))
        html += '<p><button type="button" class="ic-chip" data-tout="1">' + (tout ? L.less : L.all(avenir.length)) + '</button></p>';
    } else html += '<p class="ic-note">' + L.none + '</p>';
    (data.notes || []).forEach(function (t) { html += '<p class="ic-note">' + esc(t) + '</p>'; });
    var und = (data.undated || []).filter(function (e) { return !hidden[e.k]; });
    if (und.length) html += '<div class="ic-dayblock"><h5>' + L.undated + '</h5>' +
        und.map(function (e) { var o = {}; for (var k in e) o[k] = e[k]; o.h = ""; o.u = lien(e); return ligne(o); }).join("") + '</div>';
    if (data.maj) html += '<p class="ic-src">' + (data.repli ? cap(L.unreachable(esc(data.maj))) : L.updated + ' ' + esc(data.maj)) +
      (data.src ? '. ' + L.source + COLON + '<a href="' + esc(data.src.url) + '">' + esc(data.src.label) + '</a>' : '') +
      (data.srcnote ? '. ' + esc(data.srcnote) : '') + '.</p>';
    html += '</div>';
    root.innerHTML = html;
  }

  root.addEventListener("click", function (e) {
    var t = e.target.closest ? e.target.closest("[data-d],[data-k],[data-tout]") : null;
    if (!t || !root.contains(t)) return;
    if (t.getAttribute("data-tout")) { tout = !tout; render(); if (!tout) { var ag = root.querySelector(".ic-agenda"); if (ag && ag.scrollIntoView) ag.scrollIntoView(); } }
    else if (t.getAttribute("data-d")) { sel = t.getAttribute("data-d"); render();
      var det = root.querySelector(".ic-detail"); if (det && det.scrollIntoView) det.scrollIntoView({ block: "nearest", behavior: "smooth" }); }
    else { var k = t.getAttribute("data-k"); hidden[k] = !hidden[k]; render(); }
  });
  render();
})();
</script>
