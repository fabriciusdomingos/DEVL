# Builds the Publications page from publications.bib (BibTeX).
# You normally don't need to edit this file: replace/edit publications.bib.

invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))

bib_file <- "publications.bib"

# Names to show in bold in the author lists (matched on "Surname, Initial").
# Empty = no bold. Example to bold someone: c("Domingos, F")
highlight_names <- character(0)

# ---------------------------------------------------------------------------
# Small BibTeX reader (handles nested braces, quotes and LaTeX accents)
# ---------------------------------------------------------------------------

latex_to_utf8 <- function(x) {
  acc <- list(
    "'"  = c(a="á", e="é", i="í", o="ó", u="ú", A="Á", E="É", I="Í", O="Ó", U="Ú", c="ć", n="ń", y="ý"),
    "`"  = c(a="à", e="è", i="ì", o="ò", u="ù", A="À", E="È", O="Ò"),
    "^"  = c(a="â", e="ê", i="î", o="ô", u="û", A="Â", E="Ê", O="Ô"),
    "~"  = c(a="ã", o="õ", n="ñ", A="Ã", O="Õ", N="Ñ"),
    "\"" = c(a="ä", e="ë", i="ï", o="ö", u="ü", A="Ä", O="Ö", U="Ü"),
    "c"  = c(c="ç", C="Ç", s="ş")
  )
  # dotless i/j used with accents: {\'\i}
  x <- gsub("\\\\([ij])(?![a-zA-Z])", "\\1", x, perl = TRUE)
  for (cmd in names(acc)) {
    for (ch in names(acc[[cmd]])) {
      cq <- if (grepl("[a-z]", cmd)) paste0(cmd, " ?") else gsub("([\\^\"'`~])", "\\\\\\1", cmd)
      # forms: {\'e}  \'{e}  \'e  {\c{c}}  \c{c}  \c c
      pats <- c(sprintf("\\{\\\\%s\\{?%s\\}?\\}", cq, ch),
                sprintf("\\\\%s\\{%s\\}", cq, ch),
                sprintf("\\\\%s%s", cq, ch))
      for (p in pats) x <- gsub(p, acc[[cmd]][[ch]], x, perl = TRUE)
    }
  }
  x <- gsub("\\\\&", "&", x)
  x <- gsub("\\\\%", "%", x)
  x <- gsub("\\\\textendash\\s*|--", "–", x)
  x <- gsub("\\\\textit\\{([^}]*)\\}|\\\\emph\\{([^}]*)\\}", "<em>\\1\\2</em>", x)
  x <- gsub("\\$\\\\times\\$", "×", x)
  x <- gsub("[{}]", "", x)          # remove remaining protective braces
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

read_bib <- function(path) {
  txt <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  chars <- strsplit(txt, "")[[1]]
  n <- length(chars); i <- 1; entries <- list()
  while (i <= n) {
    if (chars[i] != "@") { i <- i + 1; next }
    # entry type
    j <- i + 1
    while (j <= n && chars[j] != "{" && chars[j] != "(") j <- j + 1
    type <- tolower(trimws(paste(chars[(i + 1):(j - 1)], collapse = "")))
    # find matching closing brace of the entry
    depth <- 0; k <- j
    repeat {
      if (chars[k] == "{" || chars[k] == "(") depth <- depth + 1
      if (chars[k] == "}" || chars[k] == ")") depth <- depth - 1
      if (depth == 0 || k >= n) break
      k <- k + 1
    }
    body <- paste(chars[(j + 1):(k - 1)], collapse = "")
    i <- k + 1
    if (type %in% c("comment", "preamble", "string")) next
    entries[[length(entries) + 1]] <- c(list(type = type), parse_fields(body))
  }
  entries
}

parse_fields <- function(body) {
  b <- strsplit(body, "")[[1]]
  n <- length(b)
  p <- which(b == ",")[1]                     # skip the citation key
  if (is.na(p)) return(list())
  i <- p + 1; out <- list(key = trimws(paste(b[seq_len(p - 1)], collapse = "")))
  while (i <= n) {
    while (i <= n && grepl("[\\s,]", b[i], perl = TRUE)) i <- i + 1
    if (i > n) break
    s <- i
    while (i <= n && b[i] != "=") i <- i + 1
    if (i > n) break
    name <- tolower(trimws(paste(b[s:(i - 1)], collapse = "")))
    i <- i + 1
    while (i <= n && grepl("\\s", b[i], perl = TRUE)) i <- i + 1
    if (b[i] == "{") {
      depth <- 1; s <- i + 1; i <- i + 1
      while (i <= n && depth > 0) {
        if (b[i] == "{") depth <- depth + 1
        if (b[i] == "}") depth <- depth - 1
        i <- i + 1
      }
      val <- paste(b[s:(i - 2)], collapse = "")
    } else if (b[i] == "\"") {
      s <- i + 1; i <- i + 1; depth <- 0
      while (i <= n && !(b[i] == "\"" && depth == 0)) {
        if (b[i] == "{") depth <- depth + 1
        if (b[i] == "}") depth <- depth - 1
        i <- i + 1
      }
      val <- paste(b[s:(i - 1)], collapse = ""); i <- i + 1
    } else {
      s <- i
      while (i <= n && b[i] != ",") i <- i + 1
      val <- trimws(paste(b[s:(i - 1)], collapse = ""))
    }
    out[[name]] <- val
  }
  out
}

# ---------------------------------------------------------------------------
# Formatting
# ---------------------------------------------------------------------------

esc <- function(x) htmltools::htmlEscape(x)
# escape text but keep the <em> tags produced from \textit{} / \emph{}
esc_em <- function(x) gsub("&lt;(/?)em&gt;", "<\\1em>", esc(x))

format_authors <- function(a) {
  if (is.null(a)) return("")
  people <- trimws(strsplit(a, "\\s+and\\s+")[[1]])
  etal <- tolower(people[length(people)]) == "others"
  if (etal) people <- people[-length(people)]
  fmt1 <- function(p) {
    p <- latex_to_utf8(p)
    if (grepl(",", p)) {
      last <- trimws(sub(",.*", "", p)); first <- trimws(sub("^[^,]*,", "", p))
    } else {
      w <- strsplit(p, " ")[[1]]; last <- w[length(w)]; first <- paste(w[-length(w)], collapse = " ")
    }
    parts <- strsplit(gsub("-", " -", first), "\\s+")[[1]]
    # drop empty bits and name particles (de, da, do, dos, van...) from initials
    parts <- parts[nzchar(parts) & !tolower(parts) %in% c("de", "da", "do", "dos", "das", "del", "van", "von", "der")]
    initials <- paste(vapply(parts, function(w) {
      if (startsWith(w, "-")) return(paste0("-", substr(w, 2, 2)))
      if (grepl("^[A-Z]{1,4}$", w)) return(w)        # already initials, e.g. "MCB"
      substr(w, 1, 1)
    }, ""), collapse = "")
    nm <- if (nzchar(initials)) paste0(last, " ", initials) else last
    key <- tolower(paste0(last, ", ", substr(first, 1, 1)))
    if (any(startsWith(key, tolower(highlight_names)))) paste0("<strong>", esc(nm), "</strong>") else esc(nm)
  }
  out <- vapply(people, fmt1, "")
  if (length(out) > 15) { out <- out[1:12]; etal <- TRUE }
  paste0(paste(out, collapse = ", "), if (etal) " et al." else "")
}

is_preprint <- function(e) {
  venue <- tolower(paste(c(e$journal, e$publisher, e$howpublished, e$note, ""), collapse = " "))
  isTRUE(e$type == "unpublished") ||
    grepl("biorxiv|ecoevorxiv|arxiv|preprint|research square|authorea", venue)
}

format_entry <- function(e, show_year = FALSE) {
  f <- function(k) if (!is.null(e[[k]]) && nzchar(e[[k]])) latex_to_utf8(e[[k]]) else NULL
  title <- esc_em(sub("[.]$", "", f("title") %||% "Untitled"))
  venue <- f("journal") %||% f("booktitle") %||% f("publisher") %||% f("howpublished")
  details <- ""
  if (!is.null(f("volume"))) details <- f("volume")
  if (!is.null(f("number"))) details <- paste0(details, "(", f("number"), ")")
  if (!is.null(f("pages"))) {
    pg <- gsub("--?|–", "–", f("pages"))
    pg <- sub("^(\\w+)–\\1$", "\\1", pg)          # "376–376" -> "376"
    details <- paste0(details, if (nzchar(details)) ": " else "", pg)
  }

  doi <- f("doi")
  if (!is.null(doi)) doi <- sub("^https?://(dx\\.)?doi\\.org/", "", doi)
  url <- if (!is.null(doi)) paste0("https://doi.org/", doi) else f("url")
  # no DOI or URL: link the title to a Google Scholar search for it
  if (is.null(url)) url <- paste0("https://scholar.google.com/scholar?q=",
                                  utils::URLencode(paste0('"', gsub("<[^>]+>", "", f("title") %||% ""), '"'), reserved = TRUE))

  title_html <- if (!is.null(url)) sprintf('<a href="%s">%s</a>', esc(url), title) else title
  authors <- format_authors(e$author)
  chapter <- isTRUE(e$type %in% c("incollection", "inbook")) && !is.null(f("booktitle"))
  paste0(
    '<li class="pub">',
    authors,
    if (show_year && !is.null(f("year"))) sprintf(" (%s).", f("year")) else if (endsWith(authors, ".")) "" else ".",
    " ",
    sprintf('<span class="pub-title">%s</span>%s', title_html, if (grepl("[?!]$", title)) "" else "."),
    if (!is.null(venue)) sprintf(" %s<em>%s</em>", if (chapter) "In: " else "", gsub("</?em>", "", esc_em(venue))) else "",
    if (nzchar(details)) paste0(", ", esc(details)) else "",
    if (!is.null(venue) || nzchar(details)) "." else "",
    if (chapter && !is.null(f("publisher")) && !identical(f("publisher"), venue)) paste0(" ", esc(f("publisher")), ".") else "",
    # books/chapters: the linked title is enough, no separate DOI text
    if (!is.null(doi) && !chapter && !identical(e$type, "book")) sprintf(' <a class="pub-doi" href="%s">doi:%s</a>', esc(url), esc(doi)) else "",
    extras_html(e),
    "</li>"
  )
}

# Second line under an entry: PDF download (or open-access note) + soundtrack.
# PDFs: put the file in the pdfs/ folder named after the entry's key in the
# .bib file, e.g. @article{domingos2014out, ...  ->  pdfs/domingos2014out.pdf
pdf_folder <- "pdfs"
extras_html <- function(e) {
  out <- character(0)
  pdf <- file.path(pdf_folder, paste0(e$key %||% "", ".pdf"))
  if (!is.null(e$key) && file.exists(pdf)) {
    out <- c(out, sprintf('<a class="pub-pdf" href="%s" download><iconify-icon icon="mdi:file-pdf-box"></iconify-icon> Download PDF</a>', esc(pdf)))
  } else if (!is_preprint(e) && !identical(tolower(e$category %||% ""), "preprint")) {
    out <- c(out, '<span class="pub-oa"><iconify-icon icon="academicons:open-access"></iconify-icon> Open access at the publisher\'s page</span>')
  }
  # optional  soundtrack = {YouTube link}  field in the .bib file
  if (!is.null(e$soundtrack) && nzchar(trimws(e$soundtrack)))
    out <- c(out, sprintf('<a class="pub-soundtrack" href="%s"><iconify-icon icon="mdi:youtube"></iconify-icon> Read this paper with the correct soundtrack</a>',
                          esc(trimws(e$soundtrack))))
  if (length(out)) paste0('<div class="pub-extras">', paste(out, collapse = ""), "</div>") else ""
}

render_publications <- function() {
  if (!file.exists(bib_file) || length(entries <- read_bib(bib_file)) == 0) {
    cat("::: {.callout-note}\nThe publication list is coming soon.\n:::\n")
    return(invisible())
  }
  years <- vapply(entries, function(e) {
    y <- gsub("\\D", "", e$year %||% ""); if (nzchar(y)) substr(y, 1, 4) else "In press"
  }, "")
  ord <- order(years != "In press", -suppressWarnings(as.numeric(ifelse(years == "In press", NA, years))),
               vapply(entries, function(e) latex_to_utf8(e$title %||% ""), ""))
  entries <- entries[ord]; years <- years[ord]
  cats <- vapply(entries, pub_category, "")
  art <- cats == "article"

  # jump links at the top
  links <- c(
    if (any(cats == "preprint")) '<a href="#preprints">Preprints</a>',
    sprintf('<a href="#y%s">%s</a>', unique(years[art]), unique(years[art])),
    if (any(cats == "commentary")) '<a href="#commentaries">Commentaries</a>',
    if (any(cats == "scicomm")) '<a href="#science-communication">Science communication</a>',
    if (any(cats == "book"))    '<a href="#books-and-chapters">Books and chapters</a>'
  )
  cat(sprintf('<nav class="pub-jump">%s</nav>\n\n', paste(links, collapse = "\n")))

  cat('<p class="pub-count">For the most up-to-date list, see <a href="https://scholar.google.com/citations?hl=en&amp;user=ryZ5TIsAAAAJ">Google Scholar</a>.</p>\n\n')

  section <- function(heading, id, sel, show_year = FALSE) {
    if (!any(sel)) return(invisible())
    cat(sprintf("## %s {#%s}\n\n", heading, id))
    cat('<ul class="pub-list">\n')
    cat(paste(vapply(entries[sel], format_entry, "", show_year = show_year), collapse = "\n"))
    cat("\n</ul>\n\n")
  }

  section("Preprints", "preprints", cats == "preprint", show_year = TRUE)
  for (y in unique(years[art])) section(y, paste0("y", y), art & years == y)
  section("Commentaries", "commentaries", cats == "commentary", show_year = TRUE)
  section("Science communication", "science-communication", cats == "scicomm", show_year = TRUE)
  section("Books and chapters", "books-and-chapters", cats == "book", show_year = TRUE)
}

# Which section an entry goes to. You can force it in the .bib file with a
# field like:  category = {scicomm}   (preprint, article, commentary, scicomm or book)
pub_category <- function(e) {
  if (!is.null(e$category)) return(tolower(trimws(e$category)))
  if (is_preprint(e)) return("preprint")
  if (grepl("^\\s*\\{?Digest:", e$title %||% "")) return("scicomm")
  if (isTRUE(e$type %in% c("book", "incollection", "inbook"))) return("book")
  "article"
}

`%||%` <- function(a, b) if (is.null(a)) b else a
