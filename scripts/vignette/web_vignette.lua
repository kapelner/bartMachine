-- Used by build_web_vignette.R: puts LaTeX's numbers on the headings, equations, figures and tables of the web vignette.

local numbers = {}
for line in io.lines(os.getenv("WEB_VIGNETTE_NUMBERS")) do
  local label, number = line:match("^(.-)\t(.*)$")
  numbers[label] = number
end

local function prefix_caption(caption, text)
  local first = caption.long[1]
  if first then
    first.content:insert(1, pandoc.Space())
    first.content:insert(1, pandoc.Strong(text))
  end
end

local function table_number(id)
  return id ~= "" and numbers[id]
end

-- Headings are counted, as some have no label; a label numbered with a letter starts the appendix.
local counts, appendix = {0, 0, 0}, false
local function number_heading(h)
  if h.classes:includes("unnumbered") then return end
  local level = h.level
  -- \paragraph (level 4 here) is not numbered in the PDF either (LaTeX's secnumdepth is 3)
  if level > 3 then return end
  if level == 1 and not appendix and (numbers[h.identifier] or ""):match("^%u$") then
    appendix, counts = true, {0, 0, 0}
  end
  counts[level] = counts[level] + 1
  for i = level + 1, 3 do counts[i] = 0 end
  local parts = {}
  for i = 1, level do parts[i] = tostring(counts[i]) end
  if appendix then parts[1] = string.char(64 + counts[1]) end
  local number = table.concat(parts, ".")
  local expected = numbers[h.identifier]
  if expected and expected ~= number then
    error("heading " .. h.identifier .. " is " .. expected .. " in the PDF but " .. number .. " here")
  end
  h.content:insert(1, pandoc.Space())
  h.content:insert(1, pandoc.Str(number))
  return h
end

-- The MathJax of pkgdown fails to load the extension that has \boldsymbol, so use commands that it has built in.
local function bold(text)
  text = text:gsub("\\boldsymbol{\\mathcal{(%u)}}", "\\mathbfcal{%1}")
  text = text:gsub("\\boldsymbol{(%a)}", "\\mathbfit{%1}"):gsub("\\boldsymbol{(%d)}", "\\mathbf{%1}")
  text = text:gsub("\\boldsymbol{\\(%u%a+)}", "\\mathbf{\\%1}")  -- an upper-case Greek letter, e.g. \Sigma
  if text:find("\\boldsymbol", 1, true) then error("\\boldsymbol that the web page cannot show: " .. text) end
  return text
end

local function number_equation(m)
  m.text = bold(m.text)
  local label = m.mathtype == "DisplayMath" and m.text:match("\\label{([^}]+)}")
  if not label then return m end
  local text = m.text:gsub("%s*\\label{[^}]+}", "")
  return pandoc.Span({pandoc.Math("DisplayMath", text .. "\\tag{" .. numbers[label] .. "}")}, pandoc.Attr(label))
end

-- Parts of figures drawn 5.4 inches wide, as the figures of the assumption checks shown at half the text width: at that width their text has the
-- same size. (The other parts fill the column: they are drawn 7 inches wide, with smaller text.)
local half_width = {["fig:independence_order"] = true, ["fig:independence_groups"] = true, ["fig:independence_coordinates"] = true}

local function number_figure(f)
  local number = numbers[f.identifier]
  local alt = pandoc.utils.stringify(f.caption.long)
  if number then
    -- A part of a figure is numbered 7a: show "(a)" under the part, as in the PDF.
    local part = number:match("^%d+(%l)$")
    prefix_caption(f.caption, part and ("(" .. part .. ")") or ("Figure " .. number .. ":"))
  end
  return f:walk({Image = function(i)
    if #i.caption == 0 then i.caption = {pandoc.Str(alt)} end
    -- A width given as a share of the text width is kept; one in inches fills the column.
    local share = (i.attributes.width or ""):match("^[%d.]+%%$")
    i.attributes.width, i.attributes.height = nil, nil
    if half_width[f.identifier] then share = "50%" end
    -- The figure around the parts walks their images again: keep what their own figure set.
    if not share and (i.attributes.style or ""):find("; width: 50%", 1, true) then return i end
    -- Figures narrower than the column are centered.
    i.attributes.style = "display: block; margin-left: auto; margin-right: auto; " ..
      (share and ("width: " .. share) or "max-width: 100%")
    return i
  end})
end

local function number_table(t)
  local number = table_number(t.identifier)
  if number then prefix_caption(t.caption, "Table " .. number .. ":") end
  return t
end

-- pandoc keeps the label of a table on a Div around it.
local function number_table_div(d)
  local number = table_number(d.identifier)
  if not number or not d.identifier:match("^tab:") then return end
  return d:walk({Table = function(t)
    if t.identifier == "" then prefix_caption(t.caption, "Table " .. number .. ":") end
    return t
  end})
end

function Pandoc(doc)
  local abstract = doc.meta.abstract
  doc = doc:walk({Header = number_heading, Math = number_equation, Figure = number_figure, Table = number_table})
  doc = doc:walk({Div = number_table_div})
  if abstract then
    local blocks = pandoc.utils.type(abstract) == "Blocks" and abstract or pandoc.Blocks({pandoc.Para(abstract)})
    blocks:insert(1, pandoc.Para({pandoc.Strong("Abstract")}))
    doc.blocks = blocks .. doc.blocks
  end
  -- A colon in an id breaks the table of contents of pkgdown.
  local function plain_id(x)
    x.identifier = x.identifier:gsub(":", "-")
    return x
  end
  doc = doc:walk({Header = plain_id, Span = plain_id, Div = plain_id, Figure = plain_id, Table = plain_id, Link = function(l)
    if l.target:sub(1, 1) == "#" then l.target = l.target:gsub(":", "-") end
    l.attributes["reference"], l.attributes["reference-type"] = nil, nil
    return l
  end})
  -- The references go before the appendix, as in the PDF.
  local at = #doc.blocks + 1
  for i, b in ipairs(doc.blocks) do
    local found = false -- pandoc may keep the appendix in a Div
    pandoc.Blocks({b}):walk({Header = function(h) found = found or h.identifier:match("^app%-") ~= nil end})
    if found then at = i break end
  end
  if at > #doc.blocks then error("no appendix to put the references before") end
  doc.blocks:insert(at, pandoc.Header(1, "References", pandoc.Attr("references", {"unnumbered"})))
  doc.blocks:insert(at + 1, pandoc.Div({}, pandoc.Attr("refs")))
  return doc
end
