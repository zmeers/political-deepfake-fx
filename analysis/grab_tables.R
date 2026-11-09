files <- sort(list.files(
  path = "dataverse_replication/extracted_contents/home/archive/tables",
  pattern = "\\.tex$",
  full.names = FALSE
))

lines <- c(
  "---",
  'title: "Combined Regression Tables"',
  "format:",
  "  pdf:",
  "    keep-tex: true",
  "header-includes:",
  "  - \\usepackage{booktabs}",
  "---",
  "",
  "```{=latex}"
)

for (file in files) {
  lines <- c(
    lines,
    paste0("% ", file),
    paste0("\\input{../dataverse_replication/extracted_contents/home/archive/tables/", file, "}"),
    "\\clearpage",
    ""
  )
}

lines <- c(lines, "```")

writeLines(lines, "analysis/table_results_combined.qmd")