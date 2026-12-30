# After each render, for the pages that were rendered. Quarto runs it in site/
# 1. The address of our two stylesheets gets a version, as asset() does for the scripts.
#    Else a browser can keep an old stylesheet for a new page.
# 2. The first lines of a page become its description, which search engines, chats and
#    social media show beside a link. So there is no second text to keep up to date.

pages <- strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"), "\n")[[1]]
if (!length(pages)) {
  pages <- list.files("_site", "^(index|404)\\.html$", recursive = TRUE, full.names = TRUE)
}
pages <- c(pages, "_site/404.html") # not rendered, so not in the list

version_styles <- function(html) {
  for (css in c("styles.css", "components.css")) {
    html <- gsub(
      sprintf("(href=\"[./a-z]*assets/%s)(\\?v=[0-9a-f]+)?\"", css),
      sprintf("\\1?v=%s\"", substr(tools::md5sum(file.path("assets", css)), 1, 8)),
      html,
      useBytes = TRUE
    )
  }
  html
}

# The text of the first lines, without hints on how to use the page. NA if there are none
first_lines <- function(file) {
  lede <- xml2::xml_find_first(xml2::read_html(file), "//*[contains(@class, 'oa-lede')]")
  xml2::xml_remove(xml2::xml_find_all(lede, ".//*[contains(@class, 'oa-how-to')]"))
  trimws(gsub("\\s+", " ", xml2::xml_text(lede)))
}

add_description <- function(html, file) {
  if (grepl("<meta name=\"description\"", html, fixed = TRUE, useBytes = TRUE)) {
    return(html)
  }
  text <- first_lines(file)
  if (is.na(text)) {
    return(html)
  }
  for (x in list(c("&", "&amp;"), c("\"", "&quot;"), c("<", "&lt;"))) {
    text <- gsub(x[1], x[2], text, fixed = TRUE)
  }
  tags <- sprintf(
    "<meta name=\"description\" content=\"%s\">\n<meta property=\"og:description\" content=\"%s\">\n",
    text,
    text
  )
  at <- regexpr("</head>", html, fixed = TRUE, useBytes = TRUE)
  stopifnot(at > 0)
  html <- charToRaw(html)
  rawToChar(c(html[seq_len(at - 1)], charToRaw(enc2utf8(tags)), html[at:length(html)]))
}

for (f in pages[grepl("\\.html$", pages) & file.exists(pages)]) {
  old <- readChar(f, file.size(f), useBytes = TRUE)
  new <- add_description(version_styles(old), f)
  if (!identical(old, new)) writeChar(new, f, eos = NULL, useBytes = TRUE)
}
