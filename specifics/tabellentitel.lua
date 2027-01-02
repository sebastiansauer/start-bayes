-- Entfernt die englischen Standardtitel, die print_md()/display() (easystats)
-- selbst über Tabellen setzen ("Fixed Effects", ...). Sonst stünde neben der
-- deutschen Beschriftung (tbl-cap) ein zweiter Titel an der Tabelle.
local titel = {
  "^Fixed Effects",
  "^Correlation Matrix",
  "^Highest Density Interval",
}

function Table(el)
  local text = pandoc.utils.stringify(el.caption.long)
  for _, muster in ipairs(titel) do
    if text:match(muster) then
      el.caption.long = pandoc.Blocks({})
      return el
    end
  end
end
