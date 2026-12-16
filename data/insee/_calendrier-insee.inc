<!-- Calendrier visuel des publications de l'Insee, inséré tel quel par data/insee/calendrier.qmd (extension .inc : le dépôt ignore les .html),
     sur le modèle du calendrier des cours ENPC (enpc/_calendrier-widget.html).
     La page fournit :
       <div id="insee-cal" class="insee-cal"></div>
       <script type="application/json" id="insee-cal-data">{maj, events, notes, undated}</script>
     events  : [{d: "AAAA-MM-JJ", h: "8h45", t: titre, f: titre complet (facultatif),
                 c: collection (Insee Première...), k: ind | pub | conf}]
     notes   : ["Semaine du 21 au 24 décembre 2026 : pas de publication.", ...]
     undated : [{t, f, c, k}]  (publications annoncées sans date)
     « Aujourd'hui », la prochaine publication et les comptes à rebours sont calculés
     dans le navigateur (date du lecteur). -->
<style>
.insee-cal { --ind:#257de0; --pub:#f47230; --conf:#7a57ff; --ink:#2c3e50; --muted:#7b8a8b; --line:#e3e8ee;
  margin: .5rem 0 1.5rem; font-size: .9rem; color: var(--ink); }
.insee-cal a { text-decoration: none; }
.insee-cal a:hover { text-decoration: underline; }
/* Cartes du haut */
.insee-cal .ic-top { display:flex; gap:1.1rem; flex-wrap:wrap; margin-bottom:1.1rem; }
.insee-cal .ic-card { flex:1 1 320px; border:1px solid var(--line); border-left:6px solid var(--accent, var(--ind));
  border-radius:8px; padding:.85rem 1.05rem; background:#fff; }
.insee-cal .ic-card .lbl { font-size:.72rem; text-transform:uppercase; letter-spacing:.06em; color:var(--muted); font-weight:600; }
.insee-cal .ic-next { display:flex; gap:1rem; align-items:flex-start; }
.insee-cal .ic-leaf { width:88px; flex:none; border-radius:8px; overflow:hidden; text-align:center;
  box-shadow:0 1px 3px rgba(0,0,0,.15); background:#fff; }
.insee-cal .ic-leaf .m { background:var(--accent, var(--ind)); color:#fff; font-weight:700; letter-spacing:.08em;
  font-size:.72rem; padding:.2rem 0; text-transform:uppercase; }
.insee-cal .ic-leaf .d { font-size:1.6rem; font-weight:700; line-height:1.1; padding:.3rem 0 .05rem; }
.insee-cal .ic-leaf .w { font-size:.7rem; color:var(--muted); padding-bottom:.3rem; }
.insee-cal .ic-cd { font-size:1.25rem; font-weight:700; color:var(--accent, var(--ind)); line-height:1.25; margin:.05rem 0 .3rem; }
.insee-cal .ic-mini { list-style:none; margin:0; padding:0; }
.insee-cal .ic-mini li { margin:.12rem 0; line-height:1.3; }
.insee-cal .ic-mini .tm { display:inline-block; min-width:2.9rem; color:var(--muted); font-variant-numeric:tabular-nums; }
.insee-cal .ic-more { color:var(--muted); font-size:.82rem; margin-top:.2rem; }
.insee-cal .ic-keys { width:100%; border-collapse:collapse; margin-top:.35rem; }
.insee-cal .ic-keys td { padding:.22rem 0; border-top:1px solid #f0f2f5; vertical-align:baseline; }
.insee-cal .ic-keys tr:first-child td { border-top:0; }
.insee-cal .ic-keys .q { text-align:right; white-space:nowrap; font-variant-numeric:tabular-nums; }
.insee-cal .ic-keys .q b { color:var(--ind); }
.insee-cal .ic-keys .q.old { color:var(--muted); font-size:.82rem; }
/* Légende / filtres */
.insee-cal .ic-legend { display:flex; gap:.5rem; flex-wrap:wrap; align-items:center; margin:.2rem 0 .7rem; font-size:.8rem; color:var(--muted); }
.insee-cal .ic-chip { border:1px solid var(--line); border-radius:999px; padding:.18rem .65rem; background:#fff; cursor:pointer;
  color:var(--ink); font-size:.8rem; line-height:1.3; }
.insee-cal .ic-chip i { display:inline-block; width:.7rem; height:.7rem; border-radius:50%; margin-right:.35rem; vertical-align:-1px; }
.insee-cal .ic-chip.off { opacity:.4; text-decoration:line-through; }
.insee-cal .ic-today-key { display:inline-block; width:.8rem; height:.8rem; border-radius:3px; outline:2px solid #e74c3c; outline-offset:-2px; vertical-align:-2px; margin-right:.3rem; }
/* Mois */
.insee-cal .ic-months { display:grid; grid-template-columns:repeat(auto-fill,minmax(185px,1fr)); gap:.75rem; }
.insee-cal .ic-month { border:1px solid var(--line); border-radius:8px; padding:.5rem .55rem .55rem; background:#fff; }
.insee-cal .ic-month.cur { border-color:var(--ind); box-shadow:0 0 0 1px var(--ind); }
.insee-cal .ic-month h6 { margin:0 0 .35rem; font-size:.85rem; font-weight:700; text-align:center; text-transform:capitalize; color:var(--ink); }
.insee-cal .ic-grid { display:grid; grid-template-columns:repeat(7,1fr); gap:3px; }
.insee-cal .ic-grid .h { text-align:center; font-size:.68rem; color:var(--muted); font-weight:600; padding-bottom:.1rem; }
.insee-cal .ic-day { min-height:2.6rem; border-radius:5px; background:#f7f9fb; padding:.15rem .22rem .2rem;
  font-size:.7rem; line-height:1.1; font-variant-numeric:tabular-nums; border:0; text-align:left; color:var(--ink);
  font-family:inherit; display:flex; flex-direction:column; justify-content:space-between; align-items:stretch; }
.insee-cal .ic-day.we { background:transparent; color:#b6bfc8; }
.insee-cal .ic-day.has { background:#eef4fc; cursor:pointer; font-weight:600; }
.insee-cal .ic-day.has:hover { background:#dce9f9; }
.insee-cal .ic-day.past { opacity:.6; }
.insee-cal .ic-day.past.has { background:#f3f5f8; }
.insee-cal .ic-day.today { outline:2px solid #e74c3c; outline-offset:-2px; opacity:1; }
.insee-cal .ic-day.sel { box-shadow:0 0 0 2px var(--ink) inset; opacity:1; }
.insee-cal .ic-dots { display:flex; flex-wrap:wrap; gap:2px; margin-top:.15rem; }
.insee-cal .ic-dots i { width:5px; height:5px; border-radius:50%; display:block; }
.insee-cal .ic-dots b { font-size:.58rem; line-height:6px; color:var(--muted); font-weight:600; }
/* Détail d'un jour et agenda */
.insee-cal .ic-detail { margin:1rem 0 0; border:1px solid var(--line); border-radius:8px; padding:.75rem 1rem; background:#fbfcfd; }
.insee-cal .ic-detail h5, .insee-cal .ic-agenda h5 { margin:0 0 .4rem; font-size:.95rem; font-weight:700; }
.insee-cal .ic-detail h5 span, .insee-cal .ic-agenda h5 span { font-weight:400; color:var(--muted); font-size:.85rem; }
.insee-cal .ic-row { display:grid; grid-template-columns:3.2rem 8.6rem 1fr auto; gap:.55rem; align-items:baseline;
  padding:.32rem 0; border-top:1px solid #eef1f4; }
.insee-cal .ic-row:first-of-type { border-top:0; }
.insee-cal .ic-row .tm { color:var(--muted); font-variant-numeric:tabular-nums; }
.insee-cal .ic-tag { font-size:.7rem; font-weight:600; border-radius:4px; padding:.05rem .4rem; color:#fff; white-space:nowrap; justify-self:start; }
.insee-cal .ic-tag.ind { background:var(--ind); } .insee-cal .ic-tag.pub { background:var(--pub); } .insee-cal .ic-tag.conf { background:var(--conf); }
.insee-cal .ic-coll { font-size:.72rem; color:var(--pub); border:1px solid var(--pub); border-radius:4px; padding:0 .3rem; margin-left:.35rem; white-space:nowrap; }
.insee-cal .ic-go { font-size:.8rem; white-space:nowrap; }
.insee-cal .ic-agenda { margin-top:1.4rem; }
.insee-cal .ic-dayblock { margin:0 0 .9rem; }
.insee-cal .ic-dayblock.is-today h5::after { content:"aujourd'hui"; margin-left:.5rem; font-size:.7rem; font-weight:700; color:#fff;
  background:#e74c3c; border-radius:4px; padding:.05rem .35rem; vertical-align:2px; }
.insee-cal .ic-note { color:var(--muted); font-style:italic; margin:.2rem 0 .8rem; }
.insee-cal .ic-actions { display:flex; gap:.8rem; flex-wrap:wrap; align-items:center; margin:.2rem 0 .8rem; font-size:.85rem; }
.insee-cal .ic-btn { display:inline-block; border:1px solid var(--ind); color:var(--ind); border-radius:6px; padding:.25rem .7rem; font-weight:600; }
.insee-cal .ic-btn:hover { background:var(--ind); color:#fff; text-decoration:none; }
.insee-cal .ic-src { color:var(--muted); font-size:.8rem; }
@media (max-width: 640px) {
  .insee-cal .ic-row { grid-template-columns:2.8rem 1fr; }
  .insee-cal .ic-row .ic-tag { grid-column:2; grid-row:1; }
  .insee-cal .ic-row .ic-t { grid-column:1 / span 2; }
  .insee-cal .ic-row .ic-go { grid-column:1 / span 2; }
}
</style>
<script>
(function () {
  var root = document.getElementById("insee-cal");
  var raw = document.getElementById("insee-cal-data");
  if (!root || !raw) return;
  var data = JSON.parse(raw.textContent);
  var MOIS = ["janvier","février","mars","avril","mai","juin","juillet","août","septembre","octobre","novembre","décembre"];
  var MC = ["janv.","févr.","mars","avr.","mai","juin","juil.","août","sept.","oct.","nov.","déc."];
  var JOURS = ["dimanche","lundi","mardi","mercredi","jeudi","vendredi","samedi"];
  var TYPES = { ind: "Indicateur conjoncturel", pub: "Publication", conf: "Conférence de presse" };
  var COURT = { ind: "Indicateur", pub: "Publication", conf: "Conférence" };
  // Pages du site liées aux publications (premier motif reconnu)
  var LIENS = [
    [/^Indice des prix à la consommation/i, "IPC-2025.html"],
    [/^Comptes nationaux trimestriels/i, "CNA-2020-PIB.html"],
    [/chômage/i, "CHOMAGE-TRIM-NATIONAL.html"],
    [/^Climat des affaires/i, "CLIMAT-AFFAIRES.html"],
    [/^Estimations trimestrielles d.emploi/i, "EMPLOI-SALARIE-TRIM-NATIONAL.html"],
    [/^Dépenses de consommation des ménages/i, "CONSO-MENAGES-2020.html"],
    [/conjoncture auprès des ménages/i, "ENQ-CONJ-MENAGES.html"],
    [/^Indice de la production industrielle/i, "IPI-2021.html"],
    [/^Indices? de prix de production et d.importation/i, "IPPI-2021.html"],
    [/^Indice du coût du travail/i, "ICT-2020.html"],
    [/^Créations d.entreprises/i, "CREATIONS-ENTREPRISES.html"],
    [/statistiques sur les décès/i, "DECES-MORTALITE.html"],
    [/^Enquête mensuelle de conjoncture dans l.industrie du bâtiment/i, "ENQ-CONJ-IND-BAT.html"],
    [/^Enquête mensuelle de conjoncture dans l.industrie/i, "ENQ-CONJ-ACT-IND.html"],
    [/^Enquête mensuelle de conjoncture dans les services/i, "ENQ-CONJ-SERV.html"],
    [/^Enquête mensuelle de conjoncture dans le commerce de détail/i, "ENQ-CONJ-COM-DET.html"]
  ];
  // Indicateurs phares (carte de droite)
  var PHARES = [
    ["Inflation (IPC)", /^Indice des prix à la consommation/i],
    ["PIB (comptes trimestriels)", /^Comptes nationaux trimestriels/i],
    ["Taux de chômage (BIT)", /chômage/i],
    ["Emploi salarié", /^Estimations trimestrielles d.emploi/i],
    ["Consommation des ménages", /^Dépenses de consommation des ménages/i],
    ["Climat des affaires", /^Climat des affaires/i],
    ["Confiance des ménages", /conjoncture auprès des ménages/i]
  ];
  var DAY = 864e5;
  function parse(s) { var p = s.split("-"); return new Date(+p[0], +p[1] - 1, +p[2]); }
  function key(d) { return d.getFullYear() + "-" + ("0" + (d.getMonth() + 1)).slice(-2) + "-" + ("0" + d.getDate()).slice(-2); }
  function fmt(d) { return JOURS[d.getDay()] + " " + (d.getDate() === 1 ? "1er" : d.getDate()) + " " + MOIS[d.getMonth()]; }
  function court(d) { return JOURS[d.getDay()].slice(0, 3) + ". " + d.getDate() + " " + MC[d.getMonth()]; }
  function esc(s) { return String(s == null ? "" : s).replace(/[&<>"]/g, function (c) { return {"&":"&amp;","<":"&lt;",">":"&gt;","\"":"&quot;"}[c]; }); }
  function dans(d) { var n = Math.round((d - today) / DAY);
    return n > 1 ? "dans " + n + " jours" : n === 1 ? "demain" : n === 0 ? "aujourd'hui" : n === -1 ? "hier" : "il y a " + (-n) + " jours"; }
  function minutes(h) { var m = /^(\d{1,2})h(\d{2})?$/.exec(h || ""); return m ? +m[1] * 60 + +(m[2] || 0) : 9999; }
  function lien(t) { for (var i = 0; i < LIENS.length; i++) if (LIENS[i][0].test(t)) return LIENS[i][1]; return ""; }

  var now = new Date(), today = new Date(now.getFullYear(), now.getMonth(), now.getDate());
  var ev = (data.events || []).map(function (e) {
    var o = {}; for (var k in e) o[k] = e[k];
    o.date = parse(e.d); o.min = minutes(e.h); o.u = lien(e.t); return o;
  }).sort(function (a, b) { return a.date - b.date || a.min - b.min || (a.k > b.k ? 1 : -1); });
  if (!ev.length) return;
  var hidden = {}, sel = null;

  function visibles() { return ev.filter(function (e) { return !hidden[e.k]; }); }
  function parJour(list) { var m = {}; list.forEach(function (e) { (m[e.d] = m[e.d] || []).push(e); }); return m; }
  function titre(e) {
    return '<span class="ic-t"' + (e.f ? ' title="' + esc(e.f) + '"' : '') + '>' + esc(e.t) +
      (e.c ? '<span class="ic-coll">' + esc(e.c) + '</span>' : '') + '</span>';
  }
  function ligne(e) {
    return '<div class="ic-row"><span class="tm">' + esc(e.h || "") + '</span>' +
      '<span class="ic-tag ' + e.k + '">' + COURT[e.k] + '</span>' + titre(e) +
      (e.u ? '<a class="ic-go" href="' + e.u + '">Données →</a>' : '<span></span>') + '</div>';
  }
  function hash(t) { var h = 0; for (var i = 0; i < t.length; i++) h = (h * 31 + t.charCodeAt(i)) | 0; return (h >>> 0).toString(36); }
  function ics(list) {
    var stamp = now.toISOString().replace(/[-:]/g, "").replace(/\.\d+/, "");
    var L = ["BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//fgeerolf.com//Calendrier Insee//FR", "CALSCALE:GREGORIAN"];
    list.forEach(function (e) {
      var d = e.d.replace(/-/g, ""), h = e.min < 9999 ? ("0" + Math.floor(e.min / 60)).slice(-2) + ("0" + e.min % 60).slice(-2) + "00" : null;
      var txt = ("Insee · " + e.t + (e.c ? " (" + e.c + ")" : "")).replace(/([,;\\])/g, "\\$1");
      L.push("BEGIN:VEVENT", "UID:insee-" + d + "-" + hash(e.t) + "@fgeerolf.com", "DTSTAMP:" + stamp,
        h ? "DTSTART;TZID=Europe/Paris:" + d + "T" + h : "DTSTART;VALUE=DATE:" + d,
        h ? "DURATION:PT30M" : "DURATION:P1D", "SUMMARY:" + txt,
        "URL:https://www.insee.fr/fr/information/5235017", "END:VEVENT");
    });
    L.push("END:VCALENDAR");
    return "data:text/calendar;charset=utf-8," + encodeURIComponent(L.join("\r\n"));
  }

  function render() {
    var vis = visibles(), jours = parJour(vis);
    var avenir = vis.filter(function (e) { return e.date >= today; });
    var html = "";

    // 1. Cartes : prochaine journée de publication + indicateurs phares
    html += '<div class="ic-top">';
    var nowMin = now.getHours() * 60 + now.getMinutes();
    var prochaines = avenir.filter(function (e) { return e.date > today || e.min === 9999 || e.min >= nowMin; });
    if (prochaines.length) {
      var n = prochaines[0], jour = jours[n.d].filter(function (e) { return prochaines.indexOf(e) >= 0; });
      var acc = n.k === "ind" ? "var(--ind)" : n.k === "pub" ? "var(--pub)" : "var(--conf)";
      html += '<div class="ic-card" style="--accent:' + acc + '"><div class="ic-next">' +
        '<div class="ic-leaf"><div class="m">' + MC[n.date.getMonth()] + '</div><div class="d">' + n.date.getDate() +
        '</div><div class="w">' + JOURS[n.date.getDay()] + '</div></div><div>' +
        '<div class="lbl">Prochaines publications</div>' +
        '<div class="ic-cd">' + dans(n.date) + (n.h ? " · dès " + esc(n.h) : "") + '</div><ul class="ic-mini">' +
        jour.slice(0, 5).map(function (e) {
          return '<li><span class="tm">' + esc(e.h || "") + '</span>' + (e.u ? '<a href="' + e.u + '">' + esc(e.t) + '</a>' : esc(e.t)) + '</li>';
        }).join("") + '</ul>' +
        (jour.length > 5 ? '<div class="ic-more">et ' + (jour.length - 5) + ' autre' + (jour.length > 6 ? 's' : '') + ' ce jour-là</div>' : '') +
        (function () {
          var ap = prochaines.filter(function (e) { return e.d !== n.d; });
          if (!ap.length) return '';
          var nb = jours[ap[0].d].length;
          return '<div class="ic-more">Ensuite : ' + fmt(ap[0].date) + ' (' + dans(ap[0].date) + '), ' + nb + ' publication' + (nb > 1 ? 's' : '') + '</div>';
        })() +
        '</div></div></div>';
    } else {
      html += '<div class="ic-card"><div class="lbl">Prochaines publications</div><p class="ic-note">Aucune publication annoncée pour l\'instant.</p></div>';
    }
    var rows = PHARES.map(function (p) {
      var m = ev.filter(function (e) { return p[1].test(e.t); });
      if (!m.length) return "";
      var up = m.filter(function (e) { return e.date > today || (+e.date === +today && (e.min === 9999 || e.min >= now.getHours() * 60 + now.getMinutes())); })[0];
      var last = m.filter(function (e) { return e !== up && e.date <= today && !(up && e.date >= up.date); }).pop();
      var x = up || last, u = lien(x.t);
      var nom = u ? '<a href="' + u + '">' + p[0] + '</a>' : p[0];
      return '<tr><td>' + nom + '</td>' + (up
        ? '<td class="q"><b>' + court(up.date) + '</b>' + (up.h ? ', ' + esc(up.h) : '') + '</td>'
        : '<td class="q old">publié le ' + court(last.date) + '</td>') + '</tr>';
    }).join("");
    if (rows) html += '<div class="ic-card" style="--accent:var(--ink)"><div class="lbl">Indicateurs phares</div><' + 'table class="ic-keys">' + rows + '</' + 'table></div>';
    html += '</div>';

    // 2. Légende cliquable (filtre par type)
    html += '<div class="ic-legend">';
    ["ind", "pub", "conf"].forEach(function (k) {
      if (!ev.some(function (e) { return e.k === k; })) return;
      html += '<button type="button" class="ic-chip' + (hidden[k] ? ' off' : '') + '" data-k="' + k + '"><i style="background:var(--' + k + ')"></i>' + TYPES[k] + '</button>';
    });
    html += '<span><span class="ic-today-key"></span>Aujourd\'hui</span><span>Cliquer sur un jour pour le détail.</span></div>';

    // 3. Mois : jusqu'à trois mois d'historique, puis les mois annoncés
    var f = ev[0].date, l = ev[ev.length - 1].date;
    var debut = new Date(today.getFullYear(), today.getMonth() - 3, 1);
    if (f > debut) debut = new Date(f.getFullYear(), f.getMonth(), 1);
    if (l < today) l = today;
    var nm = (l.getFullYear() - debut.getFullYear()) * 12 + l.getMonth() - debut.getMonth() + 1;
    if (!sel) sel = avenir.length ? avenir[0].d : ev[ev.length - 1].d;
    html += '<div class="ic-months">';
    for (var i = 0; i < nm; i++) {
      var first = new Date(debut.getFullYear(), debut.getMonth() + i, 1);
      var nd = new Date(first.getFullYear(), first.getMonth() + 1, 0).getDate();
      var lead = (first.getDay() + 6) % 7;
      var cur = first.getFullYear() === today.getFullYear() && first.getMonth() === today.getMonth();
      var g = '<div class="ic-grid">' + ["L","M","M","J","V","S","D"].map(function (h) { return '<span class="h">' + h + '</span>'; }).join("");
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
        if (es) {
          dots = '<span class="ic-dots">' + es.slice(0, 8).map(function (e) { return '<i style="background:var(--' + e.k + ')"></i>'; }).join("") +
            (es.length > 8 ? '<b>+' + (es.length - 8) + '</b>' : '') + '</span>';
        }
        var tip = es ? fmt(d) + " : " + es.length + " publication" + (es.length > 1 ? "s" : "") : (+d === +today ? "Aujourd'hui" : "");
        g += es ? '<button type="button" class="' + c + '" data-d="' + k + '" title="' + esc(tip) + '">' + dd + dots + '</button>'
                : '<span class="' + c + '"' + (tip ? ' title="' + tip + '"' : '') + '>' + dd + '</span>';
      }
      html += '<div class="ic-month' + (cur ? ' cur' : '') + '"><h6>' + MOIS[first.getMonth()] + ' ' + first.getFullYear() + '</h6>' + g + '</div></div>';
    }
    html += '</div>';

    // 4. Détail du jour sélectionné
    var sj = jours[sel];
    if (sj) {
      var sd = parse(sel);
      html += '<div class="ic-detail"><h5>' + fmt(sd).replace(/^./, function (x) { return x.toUpperCase(); }) + ' ' + sd.getFullYear() +
        ' <span>· ' + dans(sd) + ' · ' + sj.length + ' publication' + (sj.length > 1 ? 's' : '') + '</span></h5>' +
        sj.map(ligne).join("") + '</div>';
    }

    // 5. Agenda des publications à venir
    html += '<div class="ic-agenda"><h4>Publications à venir</h4>';
    if (avenir.length) {
      html += '<div class="ic-actions"><a class="ic-btn" download="insee-publications.ics" href="' + ics(avenir) + '">＋ Ajouter à mon agenda (.ics)</a>' +
        '<span class="ic-src">' + avenir.length + ' publication' + (avenir.length > 1 ? 's' : '') + ' annoncée' + (avenir.length > 1 ? 's' : '') + '</span></div>';
      var vus = {};
      avenir.forEach(function (e) {
        if (vus[e.d]) return; vus[e.d] = 1;
        var es = jours[e.d];
        html += '<div class="ic-dayblock' + (+e.date === +today ? ' is-today' : '') + '"><h5>' +
          fmt(e.date).replace(/^./, function (x) { return x.toUpperCase(); }) + (+e.date === +today ? '' : ' <span>· ' + dans(e.date) + '</span>') + '</h5>' +
          es.map(ligne).join("") + '</div>';
      });
    } else html += '<p class="ic-note">Aucune publication annoncée pour l\'instant.</p>';
    (data.notes || []).forEach(function (t) { html += '<p class="ic-note">' + esc(t) + '</p>'; });
    var und = (data.undated || []).filter(function (e) { return !hidden[e.k]; });
    if (und.length) {
      html += '<div class="ic-dayblock"><h5>Date non précisée</h5>' +
        und.map(function (e) { var o = {}; for (var k in e) o[k] = e[k]; o.h = ""; o.u = lien(e.t); return ligne(o); }).join("") + '</div>';
    }
    if (data.maj) html += '<p class="ic-src">Calendrier Insee relevé le ' + esc(data.maj) +
      '. Source : <a href="https://www.insee.fr/fr/information/5235017">Insee, calendrier des publications</a>. Les jours passés viennent de l\'historique ci-dessous.</p>';
    html += '</div>';
    root.innerHTML = html;
  }

  root.addEventListener("click", function (e) {
    var t = e.target.closest ? e.target.closest("[data-d],[data-k]") : null;
    if (!t || !root.contains(t)) return;
    if (t.getAttribute("data-d")) { sel = t.getAttribute("data-d"); render();
      var det = root.querySelector(".ic-detail"); if (det && det.scrollIntoView) det.scrollIntoView({ block: "nearest", behavior: "smooth" }); }
    else { var k = t.getAttribute("data-k"); hidden[k] = !hidden[k]; render(); }
  });
  render();
})();
</script>
