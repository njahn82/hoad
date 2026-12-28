# After each render: the address of our two stylesheets gets a version, as asset() does for
# the scripts. Else a browser can keep an old stylesheet for a new page. Quarto runs it in site/
pages <- strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"), "\n")[[1]]
if (!length(pages)) pages <- list.files("_site", "^index\\.html$", recursive = TRUE, full.names = TRUE)
for (f in pages[grepl("\\.html$", pages) & file.exists(pages)]) {
  old <- new <- readChar(f, file.size(f), useBytes = TRUE)
  for (css in c("styles.css", "components.css"))
    new <- gsub(sprintf("(href=\"[./]*assets/%s)(\\?v=[0-9a-f]+)?\"", css), sprintf("\\1?v=%s\"", substr(tools::md5sum(file.path("assets", css)), 1, 8)), new, useBytes = TRUE)
  if (!identical(old, new)) writeChar(new, f, eos = NULL, useBytes = TRUE)
}
