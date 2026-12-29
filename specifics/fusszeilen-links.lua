-- Verlinkt die Fußzeile jeder Folie (::: footer) auf den zugehörigen Abschnitt
-- im Buch. Eingebunden in slides/_quarto.yml, also nur für die Foliendecks.
--
-- slides/<name>.qmd gehört zum Kapitel <name>.qmd im Repo-Wurzelverzeichnis.
-- Der Fußzeilentext wird mit den Überschriften des Kapitels verglichen (die
-- oberste Gliederungsebene hat bei gleichlautenden Überschriften Vorrang):
--   Treffer      -> Link auf das Unterkapitel (<kapitel>.html#anker)
--   kein Treffer -> Link auf das Kapitel, dazu eine Warnung beim Rendern
-- Heißt der Abschnitt im Buch anders als in der Fußzeile, gehört ein Eintrag
-- in `ausnahmen`. Fußzeilen, die schon einen Link enthalten, bleiben unberührt.
--
-- Die Standard-Fußzeile eines Decks (`footer:` im YAML-Kopf) verarbeitet Quarto
-- außerhalb der Filter; dort steht der Link auf das Kapitel direkt im YAML.

-- Vollständige Adresse, damit die Links auch in den PDFs der Folien gehen
local buch = "https://sebastiansauer.github.io/start-bayes/"

-- [Deck][Fußzeilentext] = Überschrift im Kapitel (ohne Auszeichnung),
-- "" für das ganze Kapitel oder "<datei>.html" für ein anderes Kapitel
local ausnahmen = {
  ["0350-wskt2"] = {
    ["Additionssatz"] = "Vereinigung von Ereignissen: Additionssatz",
  },
  ["0400-Verteilungen"] = {
    -- gleichnamige Überschrift ist ein Definitionstitel, der keinen Anker erhält
    ["Halbe Normalverteilung"] = "Die halbe Normalverteilung",
    ["Exponentialverteilung"] = "Die Exponentialverteilung",
  },
  ["0500-Globusversuch"] = {
    ["Abschluss"] = "Der Globusversuch als Modell für zweiwertige Zufallsversuche",
  },
  ["0800-gauss"] = {
    ["Hallo, Posteriori-Verteilung"] = "Fragen an die Posteriori-Verteilung",
    ["Vertiefung: Wahl der Priori-Werte"] = "Vertiefung",
  },
  ["1000-metrische-AV"] = {
    ["Fallbeispiel 1: y ~ b"] = "y ~ b",
    ["Fallbeispiel 2: y ~ x + b"] = "y ~ x + b",
    ["Fallbeispiel 3: Interaktion"] = "y ~ x + b + x:b",
    ["Fallbeispiel 4: Zentrierung"] = "y ~ x_c + b + x_c:b",
    ["Fallbeispiel 5: y ~ g"] = "y ~ g",
    ["Fallbeispiel 6: y ~ x1 + x2"] = "y ~ x1 + x2",
    ["Fallbeispiel 7: Standardisierung"] = "y ~ x1_z + x2_z",
  },
  ["1200-abschluss"] = {
    ["Probeklausur"] = "1250-probeklausur.html",
    ["Kochrezepte 🍲"] = "Kochrezepte",
    ["Kerngedanken Bayes"] = "Fazit",
    ["Aufgabensammlungen"] = "Aufgaben",
    ["Viel Erfolg bei der Prüfung!"] = "",
  },
}

local function text(inhalt)
  return (pandoc.utils.stringify(inhalt):gsub("%s+", " "):match("^%s*(.-)%s*$"))
end

-- Nur die Überschriftenzeilen des Kapitels, ohne Code und HTML-Kommentare.
-- (Die ganze Datei kann pandoc nicht direkt lesen: Chunk-Köpfe wie
-- ```{r name, echo = TRUE} erkennt es nicht als Code.)
local function ueberschriften(quelle)
  local zeilen, zaun = {}, nil
  for zeile in (quelle .. "\n"):gmatch("(.-)\r?\n") do
    local marke = zeile:match("^%s*(```+)")
    if zaun then
      if marke and #marke >= #zaun and zeile:match("^%s*`+%s*$") then zaun = nil end
    elseif marke then
      zaun = marke
    else
      zeilen[#zeilen + 1] = zeile
    end
  end
  local ohne_kommentare = table.concat(zeilen, "\n"):gsub("<!%-%-.-%-%->", "")
  local treffer = {}
  for zeile in (ohne_kommentare .. "\n"):gmatch("(.-)\n") do
    if zeile:match("^#+ ") then treffer[#treffer + 1] = zeile end
  end
  return table.concat(treffer, "\n\n")
end

-- Überschrift -> Anker; die Kapitelüberschrift selbst erhält "" (Seitenanfang)
local function lies_anker(pfad)
  local datei = io.open(pfad, "r")
  if not datei then return nil end
  local quelle = datei:read("a")
  datei:close()

  local anker, ebene = {}, {}
  pandoc.read(ueberschriften(quelle), "markdown"):walk({
    Header = function(el)
      local titel = text(el.content)
      if not ebene[titel] or el.level < ebene[titel] then
        ebene[titel] = el.level
        anker[titel] = el.level == 1 and "" or el.identifier
      end
    end,
  })
  return anker
end

function Pandoc(doc)
  local ordner, deck = quarto.doc.input_file:match("^(.*)[/\\]([^/\\]+)%.qmd$")
  if not deck then return nil end
  local anker -- erst lesen, wenn das Deck eine eigene Fußzeile hat

  local function ziel(fusszeile)
    local titel = (ausnahmen[deck] or {})[fusszeile] or fusszeile
    if titel:match("%.html$") then return buch .. titel end
    local id = titel == "" and "" or anker[titel]
    if not id then
      quarto.log.warning("Fußzeile \"" .. fusszeile .. "\": keine Überschrift \""
        .. titel .. "\" in " .. deck .. ".qmd, verlinke auf das Kapitel "
        .. "(Ausnahme eintragen in specifics/fusszeilen-links.lua)")
      id = ""
    end
    return buch .. deck .. ".html" .. (id ~= "" and "#" .. id or "")
  end

  return doc:walk({
    Div = function(div)
      if not div.classes:includes("footer") then return nil end
      anker = anker or lies_anker(ordner .. "/../" .. deck .. ".qmd")
      if not anker then return nil end -- kein gleichnamiges Kapitel

      local hat_link = false
      div:walk({ Link = function() hat_link = true end })
      if hat_link then return nil end

      local url = ziel(text(div.content))
      local function verlinke(block)
        block.content = { pandoc.Link(block.content, url, "",
          { target = "_blank", rel = "noopener" }) }
        return block
      end
      return div:walk({ Para = verlinke, Plain = verlinke })
    end,
  })
end
