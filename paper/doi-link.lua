--[[
doi-link.lua

GUIDE FOR READERS

Why this file exists
  In the reference list, every DOI is normally printed as a full web address,
  e.g. "https://doi.org/10.1215/00703370-9648346". This filter prints the
  linked word "DOI" instead; clicking it opens the same address. Nothing else
  in the reference list is changed, and addresses that are not DOIs (news
  sites, reports) are printed in full as before.
  Since 27 November 2026 it also corrects bibliography entries before they
  are formatted (step 0, function fix_references): it drops the status
  "pre-published" and applies the field corrections listed under
  "reference-fixes" in _paper-format.yml (working papers given their
  institution, books their place of publication).

What a "filter" is
  Quarto turns the .qmd file into a tree of elements (paragraphs, links,
  citations, ...) and passes this tree through small programs called filters
  before writing the PDF or Word file. A filter is a function that receives
  the tree, changes parts of it and hands it back. This one is written in
  Lua, the language pandoc (the converter inside Quarto) uses for filters.

Why the filter formats the citations itself
  The reference list does not exist until "citeproc" has run. Citeproc is the
  part of pandoc that replaces each [@key] with "(Author Year)" and builds
  the reference list from the .bib file. Quarto always runs its own citeproc
  as the very last step, after every user filter, so a user filter never sees
  the finished reference list. (Checked in Quarto 1.9.36: listing "citeproc"
  under "filters:" does not help, because Quarto moves it to the end again.)
  The way round this is:
    1. switch Quarto's own citeproc off in the YAML header (citeproc: false);
    2. call the same citeproc from inside this filter (step 1 below);
    3. then edit the reference list it has just produced (step 2 below).
  The citations and the reference list come out exactly as with
  "citeproc: true", because it is the same program reading the same .bib file
  and the same citation style.

Inputs and outputs
  Input:  the document tree; the bibliography named in the YAML header.
  Output: the same tree with citations formatted, the reference list filled
          in, and each DOI address shown as the linked word "DOI".

How it must be set up in the YAML header (see _paper-format.yml)
  citeproc: false
  filters:
    - path: doi-link.lua
      at: post-finalize
  "at: post-finalize" makes this the last filter to run. This matters: by then
  Quarto has replaced cross-references such as @fig-age and @tbl-ml with
  "Figure 3" and "Table 2". If citeproc ran earlier, it would take them for
  citations of papers that are missing from the .bib file.
  For the PDF, "variant: -citations" is also needed, so that pandoc writes the
  formatted citations as ordinary text instead of asking Typst to format them.

Dependencies: none beyond pandoc itself (bundled with Quarto).
]]

--- Does this web address point to the DOI resolver?
-- Returns true for "https://doi.org/..." and the older "http://dx.doi.org/..."
-- forms, false for any other address.
local function is_doi_address(address)
  -- why: in a Lua pattern "%." means a literal full stop and "^" means "at the
  -- start"; "s?" makes the "s" of https optional.
  return address:match("^https?://doi%.org/") ~= nil
      or address:match("^https?://dx%.doi%.org/") ~= nil
end

--- Replace the visible text of one link by the word "DOI", if it is a DOI.
-- A link has two parts: the address it points to (link.target) and the text
-- shown on the page (link.content). Citeproc prints a DOI with the address as
-- its own text. Returns the changed link, or nothing (= leave it alone).
local function shorten_doi_link(link)
  if not is_doi_address(link.target) then
    return nil
  end
  -- why: only touch links whose visible text is the address itself, so a link
  -- that already has a worded label (should one ever appear) is not renamed.
  local shown_text = pandoc.utils.stringify(link.content)
  if shown_text ~= link.target then
    return nil
  end
  link.content = { pandoc.Str("DOI") }
  return link
end

--- Correct entries of the bibliography before citeproc formats them.
-- Two kinds of correction (added 27 November 2026 for the citation style):
--   (a) the publication status "pre-published" is dropped from every entry.
--       Zotero exports preprints and working papers with this status, and
--       citeproc would print it ("Pre-published March 25"), which a
--       reference list should not show.
--   (b) fields listed under "reference-fixes" in the YAML metadata (see
--       _paper-format.yml) replace the fields of that entry. why: the .bib
--       file is exported automatically from Zotero and must not be edited by
--       hand, but Zotero stores several working papers as web pages without
--       the issuing institution, so they would print without it. A value of
--       "(none)" deletes the field.
-- Returns the document with the corrected entries in its metadata
-- ("references") and the .bib file no longer named ("bibliography"), so that
-- citeproc reads the corrected entries.
local function fix_references(doc)
  local refs = pandoc.utils.references(doc)
  local fixes = doc.meta["reference-fixes"] or {}
  local n_fixed = 0
  for _, ref in ipairs(refs) do
    -- (a) drop "pre-published" (written "pre-published" or "prepublished")
    if ref.status ~= nil then
      local status = pandoc.utils.stringify(ref.status):lower():gsub("[%s%-]", "")
      if status == "prepublished" then
        ref.status = nil
      end
    end
    -- (b) replace fields as listed in the metadata
    local fix = fixes[ref.id]
    if fix ~= nil then
      for field, value in pairs(fix) do
        local text = pandoc.utils.stringify(value)
        if text == "(none)" then
          ref[field] = nil
        else
          ref[field] = text
        end
      end
      n_fixed = n_fixed + 1
    end
  end
  -- why: a misspelt key in "reference-fixes" would otherwise be ignored
  -- silently and the entry would print uncorrected
  for key, _ in pairs(fixes) do
    local found = false
    for _, ref in ipairs(refs) do
      if ref.id == key then found = true break end
    end
    if not found then
      error("reference-fixes: no bibliography entry with the key " .. key)
    end
  end
  doc.meta.references = refs
  doc.meta.bibliography = nil
  doc.meta["reference-fixes"] = nil
  return doc
end

--- Main step: runs once on the whole document.
function Pandoc(doc)
  -- ---- step 0: correct bibliography entries (see fix_references) ----
  doc = fix_references(doc)

  -- ---- step 1: format citations and build the reference list ----
  -- Same program and same settings as Quarto's "citeproc: true".
  doc = pandoc.utils.citeproc(doc)

  -- ---- step 2: shorten DOI addresses inside the reference list ----
  -- Citeproc puts the reference list in a block with the identifier "refs"
  -- (the "::: {#refs}" block at the end of the .qmd). We look for that block
  -- and apply shorten_doi_link to every link inside it.
  -- why: restricted to the reference list, so a DOI address typed in the main
  -- text, a footnote or a table would still be printed in full.
  doc = doc:walk({
    Div = function(div)
      if div.identifier == "refs" then
        return div:walk({ Link = shorten_doi_link })
      end
      return nil
    end
  })

  return doc
end
