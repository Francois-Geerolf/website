-- langue-themes.lua
-- Bouton FR | EN des pages de thèmes (data/X.html). Chargé par data/_common.yml,
-- data/_common_fr.yml et les rares pages qui n'utilisent pas ces fichiers.
-- Les paires viennent de data/_themes_catalogue.csv : colonnes fr / en (page dans
-- chaque langue) et var_fr / var_en (variante « depuis 2017 »). Nouvelle
-- traduction = remplir la colonne vide du catalogue, rien d'autre à faire.
-- Page sans équivalent, ou hors de data/ : rien n'est ajouté.
-- Le bouton lui-même est data/_lang_switch.html, qui lit les hreflang posés ici.
-- ~/iCloud/website/code/langue-themes.lua est un lien vers ce fichier.
local BASE = "https://fgeerolf.com/data/"

local function lire(f)
  local h = io.open(f, "r"); if not h then return nil end
  local t = h:read("a"); h:close(); return t
end

-- Une ligne CSV -> table de champs (guillemets doublés acceptés)
local function champs(l)
  local r, i = {}, 1
  l = l:gsub("\r$", "") .. ","
  while i <= #l do
    if l:sub(i, i) == '"' then
      local j, v = i + 1, ""
      while true do
        local k = l:find('"', j, true); if not k then return r end
        v = v .. l:sub(j, k - 1)
        if l:sub(k + 1, k + 1) == '"' then v = v .. '"'; j = k + 2 else i = k + 2; break end
      end
      r[#r + 1] = v
    else
      local k = l:find(",", i, true)
      r[#r + 1] = l:sub(i, k - 1); i = k + 1
    end
  end
  return r
end

function Meta(m)
  if not quarto.doc.is_format("html") then return end
  local page = quarto.doc.input_file:gsub("\\", "/")
  local dir, nom = page:match("^(.*)/([^/]+)%.qmd$")
  if not dir or not dir:match("/data$") then return end
  local csv = lire(dir .. "/_themes_catalogue.csv")
  local bouton = lire(dir .. "/_lang_switch.html")
  if not csv or not bouton then
    quarto.log.warning("langue-themes.lua : catalogue ou _lang_switch.html introuvable"); return
  end
  local col, fr, en
  for l in csv:gmatch("[^\n]+") do
    local c = champs(l)
    if not col then
      col = {}; for i, n in ipairs(c) do col[n] = i end
    else
      for _, p in ipairs({ { "fr", "en" }, { "var_fr", "var_en" } }) do
        local a, b = c[col[p[1]]] or "", c[col[p[2]]] or ""
        if a ~= "" and b ~= "" and (a == nom or b == nom) then fr, en = a, b end
      end
    end
  end
  if not fr then return end
  local function lien(rel, lg, p)
    return '<link rel="' .. rel .. '"' .. (lg and ' hreflang="' .. lg .. '"' or "") ..
      ' href="' .. BASE .. p .. '.html">'
  end
  quarto.doc.include_text("in-header", table.concat({
    lien("canonical", nil, nom), lien("alternate", "fr", fr),
    lien("alternate", "en", en), lien("alternate", "x-default", fr) }, "\n"))
  quarto.doc.include_text("after-body", bouton)
end
