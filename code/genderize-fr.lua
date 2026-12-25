-- genderize-fr.lua
-- A simple Pandoc filter to strip inclusive writing like auteur.rice → auteur

function Str(el)
  local t = el.text

  -- common inclusive patterns
  t = t:gsub("%.rice%.s", "s")   -- auteur.rice.s -> auteurs (avant la règle du singulier)
  t = t:gsub("·rice·s", "s")     -- auteur·rice·s -> auteurs
  t = t:gsub("/rice/s", "s")     -- auteur/rice/s -> auteurs
  t = t:gsub("%.rice", "")       -- auteur.rice -> auteur
  t = t:gsub("·rice", "")        -- auteur·rice -> auteur
  t = t:gsub("/rice", "")        -- auteur/rice -> auteur
  t = t:gsub("%.e%.s", "s")      -- étudiant.e.s -> étudiants
  t = t:gsub("·e·s", "s")        -- étudiant·e·s -> étudiants
  t = t:gsub("/e/s", "s")        -- étudiant/e/s -> étudiants

  el.text = t
  return el
end

-- Menus des pages françaises : « Other Data », « Home », « X Data » viennent de _metadata.yml, communs aux deux langues.
function Meta(m)
  local l = m.lang and pandoc.utils.stringify(m.lang) or ""
  if l:sub(1, 2) == "fr" and quarto and quarto.doc and quarto.doc.is_format("html") then
    quarto.doc.include_text("after-body", [[<script>
(function () {
  if (document.documentElement.lang.slice(0, 2) !== "fr") return;
  var t = { "Other Data": "Autres données", "Home": "Accueil", "Data": "Données" };
  document.querySelectorAll(".quarto-other-links a, .subtitle a").forEach(function (a) {
    a.childNodes.forEach(function (n) {
      if (n.nodeType !== 3) return;
      var s = n.nodeValue.trim();
      if (t[s]) n.nodeValue = t[s];
      else if (/^.+ Data$/.test(s)) n.nodeValue = "Données " + s.slice(0, -5);
    });
  });
})();
</script>]])
  end
end
