--[[
keywords-docx.lua

GUIDE FOR READERS

Why this file exists
  The keywords are listed once, in the "keywords:" field of the YAML header.
  The PDF template prints them under the abstract. Word output has no place
  for keywords on the page (they only go into the file's properties), so for
  Word this filter adds a line "Keywords: a; b; c" as a last paragraph of the
  abstract. For any other output format it does nothing.

What a "filter" is
  A small program that receives the document from Quarto, changes it and
  hands it back, before the output file is written (see doi-link.lua for a
  longer explanation). This one only looks at the document's metadata, i.e.
  the fields of the YAML header.

Inputs and outputs
  Input:  the YAML fields "abstract" and "keywords".
  Output: for Word only, the abstract with a keywords paragraph appended.

Dependencies: none beyond pandoc itself (bundled with Quarto).
]]

--- Runs once on the document's metadata (the YAML header).
function Meta(meta)
  -- ---- only for Word ----
  -- FORMAT is set by pandoc to the name of the output format.
  if not FORMAT:match("docx") then
    return nil
  end
  -- Nothing to do if either field is missing.
  if meta.keywords == nil or meta.abstract == nil then
    return nil
  end

  -- ---- collect the keywords as plain text ----
  -- "keywords: [a, b]" arrives as a list; a single "keywords: a" as one item.
  local words = {}
  if pandoc.utils.type(meta.keywords) == "List" then
    for _, keyword in ipairs(meta.keywords) do
      table.insert(words, pandoc.utils.stringify(keyword))
    end
  else
    table.insert(words, pandoc.utils.stringify(meta.keywords))
  end
  local line = pandoc.Para({ pandoc.Str("Keywords: " .. table.concat(words, "; ")) })

  -- ---- append the line to the abstract ----
  -- why the two cases: a one-paragraph abstract is stored as a run of words
  -- ("Inlines"), a longer one as a list of paragraphs ("Blocks"); both are
  -- turned into a list of paragraphs before the keywords line is added.
  local abstract = meta.abstract
  local paragraphs
  if pandoc.utils.type(abstract) == "Inlines" then
    paragraphs = pandoc.Blocks({ pandoc.Para(abstract) })
  else
    paragraphs = pandoc.Blocks(abstract)
  end
  paragraphs:insert(line)
  meta.abstract = pandoc.MetaBlocks(paragraphs)
  return meta
end
