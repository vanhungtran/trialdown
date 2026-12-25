-- Guidance blocks, unnumbered, hidden and appendix headings, highlighted placeholders.

local show_guidance = true

local function read_meta(meta)
  local value = meta["trialdown-guidance"]
  if value ~= nil then
    show_guidance = pandoc.utils.stringify(value) ~= "false" and value ~= false
  end
end

-- List items would lose the guidance style, so each becomes a paragraph
local function flatten(blocks, out)
  for _, block in ipairs(blocks) do
    if block.t == "BulletList" or block.t == "OrderedList" then
      for k, item in ipairs(block.content) do
        local mark = block.t == "BulletList" and "\u{2022} " or (k .. ". ")
        for n, part in ipairs(item) do
          if part.t == "Plain" or part.t == "Para" then
            local text = pandoc.Inlines(part.content)
            if n == 1 then text:insert(1, pandoc.Str(mark)) end
            out:insert(pandoc.Para(text))
          else
            flatten({ part }, out)
          end
        end
      end
    else
      out:insert(block)
    end
  end
  return out
end

local function guidance_block(div)
  if div.classes:includes("guidance") then
    if not show_guidance then return {} end
    return pandoc.Div(flatten(div.content, pandoc.List()),
      pandoc.Attr("", {}, { ["custom-style"] = "Guidance" }))
  end
end

local function plain_heading(header)
  local style
  if header.classes:includes("hidden") and header.level == 1 then
    -- Counted, not printed: skip_hidden() in R/fields.R looks for this mark
    return pandoc.RawBlock("openxml",
      '<w:bookmarkStart w:id="0" w:name="trialdown_hidden"/><w:bookmarkEnd w:id="0"/>')
  elseif header.classes:includes("appendix") and header.level == 1 then
    style = "Appendix Heading"
  elseif header.classes:includes("unlisted") and header.level <= 2 then
    style = header.level == 1 and "TOC Heading" or "TOC Heading 2"
  elseif header.classes:includes("unnumbered") and header.level <= 2 then
    style = "Heading " .. header.level .. " Unnumbered"
  end
  if style then
    local text = pandoc.Span(header.content, pandoc.Attr(header.identifier))
    return pandoc.Div({ pandoc.Para({ text }) }, pandoc.Attr("", {}, { ["custom-style"] = style }))
  end
end

-- [text to fill in] is split over several elements by the reader. Collect them
-- from the opening to the closing bracket and give them a character style.
-- Bare numbers are left alone: [12] and [3-5] are references, [-4.2, -1.9] is an
-- interval. The rule is the same as in to_fill_in() of the package.
local function only_numbers(s)
  s = s:sub(2, -2):gsub("\226\136\146", "-"):gsub("\226\128\147", "-"):gsub("\194\160", " ")
  s = s:gsub("\226\136\158", "0"):gsub("\226\137[\164\165]", "<")
  s = s:gsub("%f[%a]to%f[%A]", ",")
  local n, reference = 0, true
  for part in (s .. ","):gmatch("([^,;]*)[,;]") do
    n = n + 1
    if not (part:match("^%s*%d+%s*$") or part:match("^%s*%d+%s*%-%s*%d+%s*$")) then
      reference = false
      if not part:match("^%s*[<>]?%s*[+-]?%s*%d*%.?%d+%s*%%?%s*$") then return false end
    end
  end
  return n > 1 or reference
end

-- A cross-reference is raw Word code by now, alone or, from officedown 0.4.3 on,
-- in a link; its runs need the style themselves
local function shade_raw(el)
  return pandoc.RawInline(el.format,
    (el.text:gsub("<w:rPr/>", '<w:rPr><w:rStyle w:val="Placeholder"/></w:rPr>')))
end

local function mark_placeholders(inlines)
  local out = pandoc.List()
  local queue = pandoc.List(inlines)
  local i = 1
  while i <= #queue do
    local el = queue[i]
    local open = el.t == "Str" and el.text:find("[", 1, true)
    local done = false
    if open then
      local parts = pandoc.List()
      local j, text = i, el.text:sub(open)
      while j <= #queue do
        local close = text ~= nil and text:find("]", 1, true)
        -- A second opening bracket first: this one is an interval such as [0, 1)
        local again = text ~= nil and text:find("[", j == i and 2 or 1, true)
        if again and (not close or again < close) then break end
        if close then
          parts:insert(pandoc.Str(text:sub(1, close)))
          local inside = pandoc.utils.stringify(pandoc.Inlines(parts))
          if only_numbers(inside) or inside:match("^%[%s*%]$") then break end
          if open > 1 then out:insert(pandoc.Str(el.text:sub(1, open - 1))) end
          out:insert(pandoc.Span(parts, pandoc.Attr("", {}, { ["custom-style"] = "Placeholder" })))
          local rest = text:sub(close + 1)
          if rest ~= "" then
            queue[j] = pandoc.Str(rest)
            i = j
          else
            i = j + 1
          end
          done = true
          break
        end
        if text ~= nil then
          parts:insert(pandoc.Str(text))
        elseif queue[j].t == "RawInline" then
          parts:insert(shade_raw(queue[j]))
        elseif queue[j].t == "Link" then
          parts:insert(queue[j]:walk({ RawInline = shade_raw }))
        else
          parts:insert(queue[j])
        end
        j = j + 1
        if j <= #queue then
          text = queue[j].t == "Str" and queue[j].text or nil
          if queue[j].t == "LineBreak" then break end
        end
      end
    end
    if not done then
      out:insert(el)
      i = i + 1
    end
  end
  return pandoc.Inlines(out)
end

-- Without a citation the list of references is empty. An unnumbered heading over
-- it is left out if no guidance stands under it; a numbered one is kept, since
-- later numbers depend on it, and gets the word "None."
local function empty_references(doc)
  local cited = doc.meta.nocite ~= nil
  doc:walk({ Cite = function() cited = true end })
  if cited then return nil end
  local out = pandoc.List()
  local heading
  for _, block in ipairs(doc.blocks) do
    if block.t == "Header" then heading = block end
    if block.t == "Div" and block.identifier == "refs" then
      local unnumbered = heading and heading.classes:includes("unnumbered")
      if not unnumbered then
        out:insert(pandoc.Para({ pandoc.Str("None.") }))
      elseif out[#out] == heading then
        out:remove()
      end
    elseif show_guidance or not (block.t == "Div" and block.classes:includes("guidance")) then
      out:insert(block)
    end
  end
  return pandoc.Pandoc(out, doc.meta)
end

return {
  { Meta = read_meta },
  { Pandoc = empty_references },
  { Div = guidance_block, Header = plain_heading },
  { Inlines = mark_placeholders }
}
