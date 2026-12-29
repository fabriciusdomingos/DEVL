# Builds the CV page from cv.yml.
# You normally don't need to edit this file: edit cv.yml instead.

source("R/people.R")   # reuses the photo, link-icon and e-mail helpers

cv_file <- "cv.yml"

# escape text, then allow *italics* and [links](https://...)
cv_fmt <- function(x) {
  if (is.null(x)) return("")
  x <- esc_links(trimws(x))
  x <- gsub("\\[([^]]+)\\]\\(([^) ]+)\\)", '<a href="\\2">\\1</a>', x, perl = TRUE)  # local links, e.g. People.html
  gsub("\\*([^*]+)\\*", "<em>\\1</em>", x, perl = TRUE)
}

cv_entry <- function(e) {
  if (!is.null(e$heading)) return(sprintf('<h3 class="cv-subhead">%s</h3>', cv_fmt(e$heading)))
  paste0(
    '<div class="cv-entry">',
    sprintf('<div class="cv-years">%s</div>', esc(e$years %||% "")),
    '<div class="cv-body">',
    if (!is.null(e$title))   sprintf('<div class="cv-title">%s</div>', cv_fmt(e$title)) else "",
    if (!is.null(e$where))   sprintf('<div class="cv-where">%s</div>', cv_fmt(e$where)) else "",
    if (!is.null(e$details)) sprintf('<div class="cv-details">%s</div>', cv_fmt(e$details)) else "",
    "</div></div>"
  )
}

render_cv <- function() {
  d <- yaml.load(paste(readLines(cv_file, encoding = "UTF-8", warn = FALSE), collapse = "\n"))

  # header: photo, name, position, bio and links (same look as the People page)
  img <- web_photo(d$photo, size = 700)
  cat(paste0(
    '<div class="pi-profile cv-header">\n',
    if (!is.null(img)) sprintf('<img class="pi-photo" src="%s" alt="Photo of %s">\n', img, esc(d$name)) else "",
    '<div class="pi-text">\n',
    sprintf('<h3>%s</h3>\n', esc(d$name)),
    if (!is.null(d$position)) sprintf('<div class="person-position">%s</div>\n', cv_fmt(d$position)) else "",
    if (!is.null(d$subtitle)) sprintf('<div class="person-position">%s</div>\n', cv_fmt(d$subtitle)) else "",
    if (!is.null(d$bio))  sprintf('<p class="cv-bio">%s</p>\n', cv_fmt(d$bio)) else "",
    if (!is.null(d$bio2)) sprintf('<p class="cv-bio">%s</p>\n', cv_fmt(d$bio2)) else "",
    links_html(d$links, show_labels = TRUE),
    '\n</div>\n</div>\n\n'
  ))

  for (s in d$sections) {
    cat(sprintf("## %s\n\n", s$title))
    if (!is.null(s$note)) cat(sprintf('<p class="cv-note">%s</p>\n\n', cv_fmt(s$note)))
    if (!is.null(s$entries)) {
      cat('<div class="cv-entries">\n')
      cat(paste(vapply(s$entries, cv_entry, ""), collapse = "\n"))
      cat("\n</div>\n\n")
    }
    if (!is.null(s$list)) {
      cat('<ul class="cv-list">\n')
      cat(paste0("<li>", vapply(s$list, cv_fmt, ""), "</li>", collapse = "\n"))
      cat("\n</ul>\n\n")
    }
  }
}
