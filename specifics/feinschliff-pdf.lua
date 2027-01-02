-- Mikrotypografie nur für den PDF-Export (eingebunden unter "titlepage-pdf").

local NBSP = "\u{00A0}"

-- 1. Das Schlusszeichen $\\square$ nie allein in eine neue Zeile setzen:
--    geschütztes Leerzeichen davor.
function Inlines(inl)
  for i = 2, #inl do
    if inl[i].t == "Math" and inl[i].text:match("^%s*\\square%s*$")
        and (inl[i - 1].t == "Space" or inl[i - 1].t == "SoftBreak") then
      inl[i - 1] = pandoc.Str(NBSP)
    end
  end
  return inl
end

-- 2. Tabellen
local function breite(text)
  return utf8.len(text) or #text
end

local function jede_zelle(tbl, f)
  local zeilen = pandoc.List({})
  zeilen:extend(tbl.head.rows)
  for _, b in ipairs(tbl.bodies) do zeilen:extend(b.body) end
  for _, z in ipairs(zeilen) do
    for k, c in ipairs(z.cells) do f(k, c) end
  end
end

function Table(tbl)
  -- Brüche: unsichtbare Stütze, damit Nenner und Zähler benachbarter Zeilen
  -- nicht zusammenstoßen
  tbl = tbl:walk({
    Math = function(m)
      if m.text:match("\\[dt]?frac") then
        m.text = m.text .. "\\rule[-1.3ex]{0pt}{4ex}"
        return m
      end
    end
  })
  -- Spaltenbreiten: Bei langen Quellzeilen leitet Pandoc feste Breiten aus den
  -- Strichen der Kopfzeile ab, oft zu schmal für Zahlen und Namen ("Ade-lie").
  -- Passt die Tabelle in ihrer natürlichen Breite in den Satzspiegel: keine
  -- festen Breiten. Sonst bekommt jede Spalte mindestens ihr längstes Wort, der
  -- Rest wird nach Textmenge verteilt. Texttabellen und Formeln bleiben.
  local feste = false
  for _, cs in ipairs(tbl.colspecs) do
    if cs[2] then feste = true end
  end
  if not feste then return tbl end
  local ZEILE = 74 -- Zeichen je Zeile (Lora 11 pt, 5.75 in)
  local voll, wort, mathe, lang = {}, {}, false, false
  for k = 1, #tbl.colspecs do voll[k], wort[k] = 1, 1 end
  jede_zelle(tbl, function(k, c)
    c.contents:walk({ Math = function() mathe = true end })
    local text = pandoc.utils.stringify(c.contents)
    voll[k] = math.max(voll[k], breite(text))
    if breite(text) > 40 then lang = true end
    for w in text:gsub("_", "_ "):gmatch("%S+") do
      wort[k] = math.max(wort[k], breite(w) + 1)
    end
  end)
  if mathe or lang then return tbl end
  local platz = ZEILE - 2.3 * #tbl.colspecs
  local sv, sw = 0, 0
  for k = 1, #voll do sv, sw = sv + voll[k], sw + wort[k] end
  for k, cs in ipairs(tbl.colspecs) do
    if sv <= platz - 3 then
      tbl.colspecs[k] = { cs[1], nil }
    else
      local rest = math.max(platz - sw, 0)
      local b = wort[k] + rest * (voll[k] - wort[k]) / math.max(sv - sw, 1)
      tbl.colspecs[k] = { cs[1], b / math.max(platz, sw) }
    end
  end
  return tbl
end
