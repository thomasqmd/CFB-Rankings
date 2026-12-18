-- Keep the last two words of a header, paragraph, or caption together, so no line
-- ends a block with a single word: the last space becomes a non-breaking one.
local function join_last(el)
  local c = el.content
  for i = #c, 1, -1 do
    if c[i].t == "Space" then
      c[i] = pandoc.Str("\u{00A0}")
      return el
    elseif c[i].t == "SoftBreak" or c[i].t == "LineBreak" then
      return el
    end
  end
  return el
end
return { { Header = join_last, Para = join_last, Plain = join_last } }
