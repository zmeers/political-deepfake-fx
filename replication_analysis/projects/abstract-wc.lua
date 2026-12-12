function Pandoc(doc)
    local m = doc.meta
    if not m.abstract then return nil end
  
    -- format the citations in a copy of the abstract, using your bibliography/CSL
    local formatted = pandoc.utils.citeproc(pandoc.Pandoc({}, m))
    local text = pandoc.utils.stringify(formatted.meta.abstract)
    local _, n = text:gsub("%S+", "")
  
    m.abstract:insert(pandoc.Para({
      pandoc.Emph({ pandoc.Str("Abstract word count: " .. n) })
    }))
    return doc
  end