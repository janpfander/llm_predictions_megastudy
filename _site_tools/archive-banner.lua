-- Adds the archive banner to the pages that were written for teams before the
-- submission deadline. The page sources stay untouched.
local archived = { call = true, faq = true, materials = true, questionnaire = true }

function Pandoc(doc)
  local input = quarto.doc.input_file or ""
  local name = input:match("([^/\\]+)%.qmd$")
  if not (name and archived[name]) or not quarto.doc.is_format("html") then
    return doc
  end
  local banner = pandoc.RawBlock("html", [[
<div class="archive-banner" role="note">
  <strong>Archived page.</strong> This page was written for participating teams before the submission deadline of 31 August 2026 and is kept for the record.
  <a href="index.html">Go to the current website</a> or <a href="archive.html">see all archived pages</a>.
</div>]])
  table.insert(doc.blocks, 1, banner)
  return doc
end
