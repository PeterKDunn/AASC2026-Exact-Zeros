-- Turn  ::: question  divs into a \begin{question}...\end{question} box (PDF/Beamer only)
function Div(el)
  if el.classes:includes("question") and (FORMAT:match("latex") or FORMAT:match("beamer")) then
    local blocks = { pandoc.RawBlock("latex", "\\begin{question}") }
    for _, b in ipairs(el.content) do table.insert(blocks, b) end
    table.insert(blocks, pandoc.RawBlock("latex", "\\end{question}"))
    return blocks
  end
end
