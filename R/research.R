# Builds the Research page from research.yml.
# You normally don't need to edit this file: edit research.yml instead.

invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))
suppressPackageStartupMessages({ library(yaml); library(magick) })

research_file <- "research.yml"
research_web  <- "images/research"   # small copies made automatically

esc <- function(x) htmltools::htmlEscape(x)
# *italics* and [links](https://...) inside text
fmt <- function(x) {
  x <- esc(trimws(x))
  x <- gsub("\\[([^]]+)\\]\\((https?://[^) ]+)\\)", '<a href="\\2">\\1</a>', x, perl = TRUE)
  gsub("\\*([^*]+)\\*", "<em>\\1</em>", x, perl = TRUE)
}

research_photo <- function(photo, width = 900) {
  if (is.null(photo) || !nzchar(photo)) return(NULL)
  src <- file.path("images", photo)
  if (!file.exists(src)) { warning("Photo not found: ", src); return(NULL) }
  dir.create(research_web, showWarnings = FALSE, recursive = TRUE)
  out <- file.path(research_web, paste0(tools::file_path_sans_ext(basename(photo)), ".jpg"))
  if (!file.exists(out) || file.mtime(src) > file.mtime(out)) {
    img <- image_orient(image_read(src))
    image_write(image_strip(image_resize(img, paste0(width, "x"))), out, format = "jpeg", quality = 82)
  }
  out
}

render_research <- function() {
  txt <- readLines(research_file, encoding = "UTF-8", warn = FALSE)
  d <- yaml.load(paste(txt, collapse = "\n"))

  if (!is.null(d$intro)) cat(sprintf('<p class="research-intro">%s</p>\n\n', fmt(d$intro)))

  side <- 0   # counts side photos, so they keep alternating left/right
  for (i in seq_along(d$lines)) {
    l <- d$lines[[i]]
    wide <- isTRUE(l$wide)
    img <- research_photo(l$photo, width = if (wide) 1600 else 900)
    if (!is.null(img) && !wide) side <- side + 1
    cat(sprintf("## %s\n\n", l$title))
    cls <- c("research-line",
             if (wide) "wide-figure" else if (side %% 2 == 0) "flip",
             if (is.null(img)) "no-photo")
    cat(sprintf('<div class="%s">\n', paste(cls, collapse = " ")))
    cat('<div class="research-text">\n')
    cat(sprintf("<p>%s</p>\n", fmt(l$text)))
    if (length(l$keywords)) {
      cat(sprintf('<div class="keywords">%s</div>\n',
                  paste(sprintf("<span>%s</span>", esc(unlist(l$keywords))), collapse = "")))
    }
    cat("</div>\n")
    if (!is.null(img)) {
      cat('<figure class="research-photo">\n')
      cat(sprintf('<img src="%s" alt="%s">\n', img, esc(gsub("\\*", "", l$credit %||% l$title))))
      if (!is.null(l$credit)) cat(sprintf("<figcaption>%s</figcaption>\n", fmt(l$credit)))
      cat("</figure>\n")
    }
    cat("</div>\n\n")
  }
}

`%||%` <- function(a, b) if (is.null(a)) b else a
