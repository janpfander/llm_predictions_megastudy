-- Adds the archive banner to the pages that were written for teams before the
-- submission deadline. The page sources stay untouched.
local archived = { call = true, faq = true, materials = true, questionnaire = true }

function Pandoc(doc)
  local input = quarto.doc.input_file or ""
  local name = input:match("([^/\\]+)%.qmd$")
  if not quarto.doc.is_format("html") or not name then
    return doc
  end
  if name == "preregistration_benchmark" then
    table.insert(doc.blocks, 1, pandoc.RawBlock("html", [[
<div class="archive-banner prereg-banner" role="note">
  <strong>Placeholder data.</strong> All results in this document come from simulated placeholder data and mock submissions, made before the human data were in. Labels such as submission_4 do not refer to the real submissions.
  The real scores are in the <a href="explorer/index.html">submission explorer</a>.
</div>]]))
    return doc
  end
  if not archived[name] then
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
