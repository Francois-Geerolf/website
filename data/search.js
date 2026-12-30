/* ---------------------------------------------------------------------------
 * data/search.js — client-side search over the whole /data catalog
 * ---------------------------------------------------------------------------
 * Reads data/search.json (built by code/_seo_search.R): every source, dataset
 * and theme. No framework, no CDN, no network beyond the one JSON fetch.
 *
 * Markup expected on the page:  <div id="dataset-search"></div>
 * Everything else (input, results list, styles) is created here.
 * ------------------------------------------------------------------------- */
(function () {
  "use strict";
  var mount = document.getElementById("dataset-search");
  if (!mount) return;
  // Per-source mode: <div id="dataset-search" data-source="insee"> restricts
  // the search to that source's datasets (no cap per source, no badge).
  var SRC = mount.getAttribute("data-source") || "";
  // Interface language: data-lang="fr" on the mount, English otherwise.
  // data-lang (page d'accueil bilingue), sinon langue de la page (index des sources)
  var FR = (mount.getAttribute("data-lang") || document.documentElement.lang || "").slice(0, 2) === "fr";

  // reuse the ?v= cache-buster from our own <script src> for the JSON too
  var V = (function () {
    var s = document.currentScript ||
            document.querySelector('script[src*="/data/search.js"]');
    var m = s && /[?&]v=([^&]+)/.exec(s.getAttribute("src") || "");
    return m ? m[1] : "";
  })();
  var JSON_URL = "/data/search.json" + (V ? "?v=" + V : "");
  var MAX = SRC ? 100 : 40;          // rows shown
  var PER_SRC = 6;       // …but no more than this many from one source

  // --- styles (once) -----------------------------------------------------
  if (!document.getElementById("dataset-search-css")) {
    var css = document.createElement("style");
    css.id = "dataset-search-css";
    css.textContent = [
      "#dataset-search{position:relative;margin:1rem 0 1.5rem}",
      "#dataset-search .ds-in{width:100%;box-sizing:border-box;padding:.6rem .8rem;",
      "font-size:1rem;border:1px solid var(--bs-border-color,#ccc);border-radius:.4rem;",
      "background:var(--bs-body-bg,#fff);color:var(--bs-body-color,#222)}",
      "#dataset-search .ds-in:focus{outline:2px solid #2c7fb8;outline-offset:1px}",
      "#dataset-search .ds-res{position:absolute;z-index:50;left:0;right:0;margin-top:.25rem;",
      "max-height:60vh;overflow-y:auto;background:var(--bs-body-bg,#fff);",
      "border:1px solid var(--bs-border-color,#ccc);border-radius:.4rem;",
      "box-shadow:0 6px 24px rgba(0,0,0,.14)}",
      "#dataset-search .ds-res:empty{display:none}",
      "#dataset-search a.ds-row{display:flex;gap:.5rem;align-items:baseline;",
      "padding:.45rem .7rem;text-decoration:none;color:inherit;border-bottom:1px solid rgba(0,0,0,.06)}",
      "#dataset-search a.ds-row:last-child{border-bottom:0}",
      "#dataset-search a.ds-row.sel,#dataset-search a.ds-row:hover{background:#e8f2f8}",
      "#dataset-search .ds-logo{flex:0 0 auto;width:18px;height:18px;object-fit:contain;",
      "border-radius:3px;background:#fff}",
      "#dataset-search .ds-logo.ph{background:transparent}",
      // theme rows have no org logo -- a grey per-theme Bootstrap icon
      // (it.i, from data/_theme_icons.csv; bi-layers if none) fills the slot,
      // mirroring theme_icon_md() in the catalog tables (_rinit.R).
      "#dataset-search .ds-logo.ds-theme{display:flex;align-items:center;",
      "justify-content:center;color:#8a8a8a;font-size:13px}",
      "#dataset-search .ds-k{flex:0 0 auto;font-size:.68rem;text-transform:uppercase;",
      "letter-spacing:.03em;padding:.08rem .35rem;border-radius:.25rem;background:#d9e6ee;color:#245}",
      // Sources stand out in one colour, the blue of the "source" badge: a
      // tinted row with a solid badge for a source itself, and a blue pill for
      // the source name at the right of each dataset row.
      "#dataset-search .ds-k.s{background:#2c6e9b;color:#fff}",
      "#dataset-search a.ds-row.src{background:#e3eff7;box-shadow:inset 3px 0 0 #2c6e9b}",
      "#dataset-search a.ds-row.src.sel,#dataset-search a.ds-row.src:hover{background:#cfe3f0}",
      "#dataset-search .src .ds-t{font-weight:600;color:#1d4f72;white-space:normal}",
      "#dataset-search .ds-k.d{background:#e5e5e5;color:#444}",
      // Themes: same treatment as sources, in the green of the "theme" badge.
      "#dataset-search .ds-k.t{background:#557a2b;color:#fff}",
      "#dataset-search a.ds-row.thm{background:#eef5e4;box-shadow:inset 3px 0 0 #557a2b}",
      "#dataset-search a.ds-row.thm.sel,#dataset-search a.ds-row.thm:hover{background:#dfebcd}",
      "#dataset-search .thm .ds-t{font-weight:600;color:#354a1c;white-space:normal}",
      "#dataset-search .thm .ds-logo.ds-theme{color:#557a2b}",
      "#dataset-search .ds-t{flex:1 1 auto;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}",
      "#dataset-search .ds-src{flex:0 0 auto;max-width:8rem;overflow:hidden;",
      "text-overflow:ellipsis;white-space:nowrap;font-size:.75rem;font-weight:600;",
      "padding:.05rem .45rem;border-radius:.6rem;background:#d9e6ee;color:#1d4f72}",
      "#dataset-search .ds-hint{padding:.5rem .7rem;color:#888;font-size:.85rem}",
      // Narrow phones: drop the source badge rather than let it shrink to
      // an unreadable "p." sliver -- the title gets the room instead.
      "@media (max-width:420px){#dataset-search .ds-src{display:none}}"
      // No dark variant: the site itself is always light.
    ].join("");
    document.head.appendChild(css);
  }

  // --- DOM -------------------------------------------------------------
  var input = document.createElement("input");
  input.type = "search";
  input.className = "ds-in";
  input.placeholder = FR
    ? (SRC ? "Rechercher dans les données " + SRC + "…" : "Rechercher un jeu de données, une source, un thème…")
    : (SRC ? "Search " + SRC + " datasets…" : "Search datasets, sources, themes…");
  input.setAttribute("aria-label", FR ? "Rechercher dans le catalogue de données" : "Search the data catalog");
  input.autocomplete = "off";
  var res = document.createElement("div");
  res.className = "ds-res";
  res.setAttribute("role", "listbox");
  mount.appendChild(input);
  mount.appendChild(res);

  // --- data -----------------------------------------------------------
  var ITEMS = null, LOADING = false, PENDING = null, LOGOS = null;
  var norm = function (s) {
    s = (s || "").toLowerCase();
    return s.normalize ? s.normalize("NFD").replace(/[̀-ͯ]/g, "") : s;
  };

  function load() {
    if (ITEMS || LOADING) return;
    LOADING = true;
    var tryUrls = [JSON_URL, "search.json" + (V ? "?v=" + V : "")], i = 0;
    (function next() {
      if (i >= tryUrls.length) { LOADING = false; render(); return; }
      fetch(tryUrls[i++], { credentials: "omit" })
        .then(function (r) { if (!r.ok) throw 0; return r.json(); })
        .then(function (j) {
          LOGOS = {};
          (j.logos || []).forEach(function (s) { LOGOS[s] = 1; });
          ITEMS = (j.items || []).map(function (it) {
            it._t = norm(it.t); it._s = norm(it.s);
            it._d = norm(it.d || ""); it._c = norm(it.c || "");
            return it;
          });
          LOADING = false;
          if (PENDING !== null) { var q = PENDING; PENDING = null; run(q); }
        })
        .catch(next);
    })();
  }

  // --- synonyms (data says "consumer price index", users type "inflation") --
  var SYN = [
    ["inflation", "cpi", "hicp", "ipc", "ipch", "price index", "consumer price",
     "prix a la consommation", "deflator", "deflateur"],
    ["gdp", "pib", "gross domestic", "produit interieur", "national accounts",
     "comptes nationaux", "value added", "valeur ajoutee"],
    ["unemployment", "chomage", "jobless", "unemployed"],
    ["employment", "emploi", "payroll", "jobs", "hours worked"],
    ["wage", "wages", "salaire", "salaires", "earnings", "compensation", "remuneration"],
    ["interest rate", "interest rates", "taux d'interet", "yield", "policy rate",
     "bond yield", "taux directeur"],
    ["exchange rate", "taux de change", "forex", "currency"],
    ["trade", "commerce", "exports", "imports", "exportations", "importations",
     "balance of payments", "balance des paiements"],
    ["debt", "dette", "borrowing", "liabilities", "deficit"],
    ["housing", "immobilier", "house price", "logement", "loyer", "rent", "mortgage"],
    ["population", "demographic", "demographie", "demography", "fertility", "mortality"],
    ["poverty", "pauvrete", "inequality", "inegalite", "income distribution"],
    ["productivity", "productivite", "tfp", "output per"],
    ["investment", "investissement", "fbcf", "capital formation"],
    ["consumption", "consommation", "household spending"],
    ["energy", "energie", "electricity", "gas", "oil", "petrole", "power"],
    ["emissions", "co2", "greenhouse", "carbon", "ges", "climat", "climate"],
    ["interest", "monetary policy", "politique monetaire", "central bank"],
    ["us", "usa", "united states", "american", "america"],
    ["uk", "united kingdom", "britain", "british", "england"],
    ["eu", "european union", "europe", "european"]
  ];
  var SYN_MAP = {};
  SYN.forEach(function (g) { g.forEach(function (w) { SYN_MAP[w] = g; }); });
  function variants(tok) { return SYN_MAP[tok] || [tok]; }

  // --- scoring --------------------------------------------------------
  var KIND_BONUS = { s: 2.2, t: 1.6, d: 0 };
  function scoreItem(it, toks) {
    var total = 0;
    for (var i = 0; i < toks.length; i++) {
      var vs = variants(toks[i]), best = 0;
      var pools = [[it._s, 3], [it._d, 3], [it._t, 1.4], [it._c, 0.9]];
      for (var p = 0; p < pools.length; p++) {
        var hay = pools[p][0]; if (!hay) continue;
        for (var v = 0; v < vs.length; v++) {
          var tk = vs[v];
          // the keyword blob, and any very short token (us, uk, g7...), only
          // count on a word boundary, so "us" does not match inside a word
          var wb = p === 3 || tk.length <= 2;
          var pos = wb ? (" " + hay).indexOf(" " + tk) : hay.indexOf(tk);
          if (pos < 0) continue;
          var exact = v === 0 ? 1 : 0.6;   // synonym hit worth a bit less
          // whole-word hit in the title reads better than a mid-word one
          var wholeWord = p === 2 &&
            new RegExp("(^|[^a-z0-9])" + tk.replace(/[.*+?^${}()|[\]\\]/g, "\\$&") +
                       "([^a-z0-9]|$)").test(hay);
          var s = pools[p][1] * exact
                * (pos === 0 && p !== 3 ? 2.2 : 1)
                * (hay === tk ? 1.7 : 1)
                * (wholeWord ? 1.25 : 1);
          if (s > best) best = s;
        }
      }
      if (best === 0) return -1;          // every token must hit somewhere
      total += best;
    }
    total += KIND_BONUS[it.k] || 0;
    total -= Math.min((it._t || "").length, 120) / 350;   // prefer concise titles
    // "how interesting is the page": number of charts on it (f, broad
    // coverage) + GoatCounter audience (r, thin but a strong signal when set)
    if (it.f) total += Math.min(Math.log(1 + it.f), 3.5) * 0.16;
    if (it.r) total += Math.min(it.r, 6) * 0.4;
    return total;
  }

  function run(q) {
    q = q.trim();
    if (!q) { res.innerHTML = ""; sel = -1; return; }
    if (!ITEMS) { PENDING = q; res.innerHTML =
      '<div class="ds-hint">' + (FR ? "Chargement du catalogue…" : "Loading catalog…") + '</div>'; load(); return; }
    var toks = norm(q).split(/\s+/).filter(Boolean);
    var out = [];
    for (var i = 0; i < ITEMS.length; i++) {
      if (SRC && (ITEMS[i].k !== "d" || ITEMS[i].s !== SRC)) continue;
      var sc = scoreItem(ITEMS[i], toks);
      if (sc >= 0) out.push([sc, ITEMS[i]]);
    }
    out.sort(function (a, b) { return b[0] - a[0]; });
    var n = out.length;
    // don't let one source (eurostat has ~16 near-identical unemployment
    // series) fill the list — cap per source so every source that matches
    // gets seen.
    var per = {}, capped = [];
    for (var k = 0; k < out.length && capped.length < MAX; k++) {
      var sk = out[k][1].s || out[k][1].k;
      per[sk] = (per[sk] || 0) + 1;
      if (SRC || per[sk] <= PER_SRC) capped.push(out[k]);
    }
    out = capped;
    if (!out.length) {
      res.innerHTML = '<div class="ds-hint">' + (FR ? "Aucun résultat pour « " : "No match for “") +
        q.replace(/[<>&]/g, "") + (FR ? " »" : "”") + "</div>";
      sel = -1; return;
    }
    var label = FR ? { s: "source", d: "données", t: "thème" } : { s: "source", d: "dataset", t: "theme" };
    var html = out.map(function (r) {
      var it = r[1];
      var logo = (LOGOS && LOGOS[it.s])
        ? '<img class="ds-logo" src="/data/logos/' + encodeURIComponent(it.s) +
          '.png" alt="" decoding="async" onerror="this.className=\'ds-logo ph\'">'
        : (it.k === "t"
          ? '<span class="ds-logo ph ds-theme" aria-hidden="true">' +
            '<i class="bi bi-' + (/^[a-z0-9-]+$/.test(it.i || "") ? it.i : "layers") +
            '"></i></span>'
          : '<span class="ds-logo ph"></span>');
      // Source slug next to the title, dataset rows only -- a source-level
      // or theme row's title already says "insee" / "inflation-france", so
      // repeating it there is just noise. Was the last-modified date (it.m)
      // until it turned out no one reads it and on mobile its fixed-width
      // span squeezed the title down to an unreadable sliver.
      return '<a class="ds-row' + ({ s: " src", t: " thm" }[it.k] || "") + '" role="option" href="' + it.u + '">' + logo +
        '<span class="ds-k ' + it.k + '">' + label[it.k] + "</span>" +
        '<span class="ds-t">' + esc(it.t) + "</span>" +
        (it.k === "d" && it.s && !SRC ? '<span class="ds-src">' + esc(it.s) + "</span>" : "") +
        "</a>";
    }).join("");
    if (n > out.length) html += '<div class="ds-hint">' + (n - out.length) + (FR
      ? " autre" + (n - out.length === 1 ? "" : "s") + " résultat" + (n - out.length === 1 ? "" : "s") + " : ajoutez un mot pour préciser"
      : " more match" + (n - out.length === 1 ? "" : "es") + " — add a word to narrow it down") + "</div>";
    res.innerHTML = html;
    sel = -1;
  }

  function esc(s) {
    return String(s).replace(/[<>&"]/g, function (c) {
      return { "<": "&lt;", ">": "&gt;", "&": "&amp;", '"': "&quot;" }[c];
    });
  }

  // --- events --------------------------------------------------------
  var sel = -1, timer = null;
  input.addEventListener("input", function () {
    clearTimeout(timer);
    var q = input.value;
    timer = setTimeout(function () { run(q); }, 90);
  });
  input.addEventListener("focus", load);
  input.addEventListener("keydown", function (e) {
    var rows = res.querySelectorAll("a.ds-row");
    if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      if (!rows.length) return;
      e.preventDefault();
      sel += e.key === "ArrowDown" ? 1 : -1;
      if (sel < 0) sel = rows.length - 1;
      if (sel >= rows.length) sel = 0;
      rows.forEach(function (r, i) { r.classList.toggle("sel", i === sel); });
      rows[sel].scrollIntoView({ block: "nearest" });
    } else if (e.key === "Enter") {
      if (sel >= 0 && rows[sel]) { window.location.href = rows[sel].href; }
      else if (rows[0]) { window.location.href = rows[0].href; }
    } else if (e.key === "Escape") {
      res.innerHTML = ""; sel = -1;
    }
  });
  document.addEventListener("click", function (e) {
    if (!mount.contains(e.target)) { res.innerHTML = ""; sel = -1; }
  });
})();
