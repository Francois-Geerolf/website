-- {{< travaux SECTION CHOIX >}} : affiche les travaux de _travaux.yml dans la langue de la page.
-- En-tête de la page : `racine` (chemin vers la racine du dépôt) et `page` (accueil, ofce, cepii, ife, ucla).
-- CHOIX : langue       textes disponibles dans la langue de la page
--         ailleurs     textes qui n'existent que dans l'autre langue, avec la mention
--                      (page française) et textes marqués « recherche: oui », dans la langue de la page
--         originaux    (page anglaise) textes écrits d'abord en anglais
--         traductions  (page anglaise) textes traduits du français
--         tous         tout, dans l'ordre de la liste
-- Titre facultatif en 3e argument : affiché seulement si la rubrique n'est pas vide.
local S = pandoc.utils.stringify

local function lire(f)
  local h = assert(io.open(f, "r"), "fichier introuvable : " .. f)
  local t = h:read("a"); h:close(); return t
end

local function mentionner(blocs, texte)
  local fait = false
  return blocs:walk({ Para = function(p)
    if fait then return nil end
    fait = true
    local m = { pandoc.Span(texte, { class = "fg-langue" }), pandoc.Space() }
    for i, x in ipairs(p.content) do
      if x.t == "Str" and x.text == "[" and p.content[i + 1] and p.content[i + 1].t == "Link" then
        p.content:insert(i, m[2]); p.content:insert(i, m[1]); return p
      end
    end
    p.content:insert(pandoc.Space()); p.content:insert(m[1]); return p
  end })
end

return { ["travaux"] = function(args, kwargs, meta)
  local section, choix = S(args[1]), S(args[2])
  local page = S(meta.lang):sub(1, 2)
  local autre = page == "fr" and "en" or "fr"
  local racine = meta["racine"] and S(meta["racine"]) or "."
  local liste = pandoc.read("---\n" .. lire(racine .. "/_travaux.yml") .. "\n---\n", "markdown").meta[section]
  assert(liste, "rubrique inconnue : " .. section)
  local nom = S(meta["page"])
  local out = pandoc.Blocks({})
  for _, e in ipairs(liste) do
    local ici, la = e[page], e[autre]
    local orig = e.en and (not e.fr or e.original)
    -- recherche: oui -> sur les pages françaises, avec les articles de recherche en anglais (« ailleurs ») même si une version française existe
    local rech = page == "fr" and e.recherche
    local ok = choix == "tous" or (choix == "langue" and ici and not rech) or (choix == "ailleurs" and (not ici or rech))
      or (choix == "originaux" and orig) or (choix == "traductions" and e.fr and e.en and not orig)
    if ok and (" " .. S(e.pages) .. " "):find(" " .. nom .. " ", 1, true) then
      local b = pandoc.read(lire(racine .. "/" .. S(ici or la)), "markdown").blocks
      local note = e[nom .. "-" .. page]
      if note then b[1].content:extend({ pandoc.Space(), pandoc.Str(S(note)) }) end
      if not ici then
        b = mentionner(b, page == "fr" and "(en anglais)" or "(in French)")
        out:insert(pandoc.Div(b, { lang = autre }))
      else out:extend(b) end
    end
  end
  if args[3] then
    if #out > 0 then out:insert(1, pandoc.Header(2, S(args[3]), { id = section .. "-" .. choix })) end
  elseif #out == 0 then quarto.log.warning("travaux : rien pour " .. section .. " " .. choix .. " (" .. nom .. ", " .. page .. ")") end
  return out
end }
