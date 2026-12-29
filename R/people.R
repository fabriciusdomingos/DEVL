# Builds the People page from people.yml.
# You normally don't need to edit this file: edit people.yml instead.

# Make sure accents print correctly even if R was started without a UTF-8 locale
invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))

suppressPackageStartupMessages({ library(yaml); library(magick) })

people_file <- "people.yml"
photo_dir   <- "images/people"
web_dir     <- "images/people/web"   # small copies made automatically

esc <- function(x) htmltools::htmlEscape(x)

# Text that may contain markdown links: [text](https://...)
esc_links <- function(x) {
  x <- gsub("\\[([^]]+)\\]\\((https?://[^) ]+)\\)", '<a href="\\2">\\1</a>', esc(x), perl = TRUE)
  gsub("(?<![\\w*])\\*([^*\\s][^*]*)\\*(?![\\w*])", "<em>\\1</em>", x, perl = TRUE)   # *italics*
}

link_icons <- c(
  email        = "mdi:email-outline",
  lattes       = "academicons:lattes",
  orcid        = "academicons:orcid",
  researchgate = "academicons:researchgate",
  scholar      = "academicons:google-scholar",
  github       = "mdi:github",
  x            = "simple-icons:x",
  twitter      = "simple-icons:x",
  bluesky      = "simple-icons:bluesky",
  instagram    = "mdi:instagram",
  linkedin     = "mdi:linkedin",
  website      = "mdi:web",
  cv           = "mdi:file-document-outline"
)
link_labels <- c(
  email = "E-mail", lattes = "Lattes", orcid = "ORCID",
  researchgate = "ResearchGate", scholar = "Google Scholar",
  github = "GitHub", x = "X (Twitter)", twitter = "X (Twitter)",
  bluesky = "Bluesky", instagram = "Instagram", linkedin = "LinkedIn",
  website = "Website", cv = "Full CV"
)

# Make (or reuse) a small web-friendly copy of a photo and return its path
web_photo <- function(photo, size = 600) {
  if (is.null(photo) || !nzchar(photo)) return(NULL)
  src <- file.path(photo_dir, photo)
  if (!file.exists(src)) {
    warning("Photo not found: ", src)
    return(NULL)
  }
  dir.create(web_dir, showWarnings = FALSE, recursive = TRUE)
  out <- file.path(web_dir, paste0(tools::file_path_sans_ext(gsub("/", "_", photo)), ".jpg"))
  if (!file.exists(out) || file.mtime(src) > file.mtime(out)) {
    img <- image_read(src)
    img <- image_orient(img)                       # respect phone rotation
    img <- image_resize(img, paste0(size, "x", size, "^"))  # shortest side = size
    img <- image_strip(img)                        # remove hidden data (GPS location, camera)
    image_write(img, out, format = "jpeg", quality = 82)
  }
  out
}

# E-mail links are written WITHOUT the address in the page (anti-spam):
# the two halves are stored reversed, and a small script in icons.html
# puts the address back together only when a visitor clicks the icon.
email_html <- function(address, icon, lab, show_labels) {
  address <- sub("^mailto:", "", trimws(address))
  parts <- strsplit(address, "@", fixed = TRUE)[[1]]
  rev_str <- function(s) paste(rev(strsplit(s, "")[[1]]), collapse = "")
  sprintf('<a href="#" class="obf-email" data-u="%s" data-d="%s" title="%s" aria-label="%s"><iconify-icon icon="%s"></iconify-icon>%s</a>',
          esc(rev_str(parts[1])), esc(rev_str(parts[2])), lab, lab, icon,
          if (show_labels) paste0(" ", lab) else "")
}

links_html <- function(links, show_labels = FALSE) {
  if (is.null(links) || length(links) == 0) return("")
  items <- vapply(names(links), function(k) {
    url  <- links[[k]]
    icon <- if (k %in% names(link_icons)) link_icons[[k]] else "mdi:link-variant"
    lab  <- if (k %in% names(link_labels)) link_labels[[k]] else k
    if (k == "email") return(email_html(url, icon, lab, show_labels))
    sprintf('<a href="%s" title="%s" aria-label="%s"><iconify-icon icon="%s"></iconify-icon>%s</a>',
            esc(url), lab, lab, icon, if (show_labels) paste0(" ", lab) else "")
  }, character(1))
  sprintf('<div class="profile-links">%s</div>', paste(items, collapse = "\n"))
}

# Wide layout (photo left, text right): used for the PI and anyone with a "bio"
pi_html <- function(p, extra_class = "") {
  img <- web_photo(p$photo, size = 700)
  paste0(
    sprintf('<div class="pi-profile %s">\n', extra_class),
    if (!is.null(img)) sprintf('<img class="pi-photo" src="%s" alt="Photo of %s">\n', img, esc(p$name)) else "",
    '<div class="pi-text">\n',
    sprintf('<h3>%s</h3>\n', esc(p$name)),
    if (!is.null(p$position)) sprintf('<div class="person-position">%s</div>\n', esc(p$position)) else "",
    if (!is.null(p$bio)) sprintf('<p>%s</p>\n', esc_links(trimws(p$bio))) else "",
    links_html(p$links, show_labels = TRUE),
    '\n</div>\n</div>\n'
  )
}

card_html <- function(p) {
  img <- web_photo(p$photo)
  photo <- if (!is.null(img)) {
    sprintf('<img class="person-photo" src="%s" alt="Photo of %s">', img, esc(p$name))
  } else {
    '<div class="person-photo person-photo-empty"><iconify-icon icon="mdi:account"></iconify-icon></div>'
  }
  paste0(
    '<div class="person-card">\n', photo, '\n',
    sprintf('<div class="person-name">%s</div>\n', esc(p$name)),
    if (!is.null(p$position)) sprintf('<div class="person-position">%s</div>\n', esc(p$position)) else "",
    if (!is.null(p$topic)) sprintf('<div class="person-topic">%s</div>\n', esc_links(p$topic)) else "",
    links_html(p$links),
    '\n</div>\n'
  )
}

render_people <- function() {
  # Read as UTF-8 explicitly so accents (é, ã, ç...) and dashes always work
  txt <- readLines(people_file, encoding = "UTF-8", warn = FALSE)
  d <- yaml.load(paste(txt, collapse = "\n"))

  cat("## Principal Investigator\n\n")
  cat(pi_html(d$pi), "\n\n")

  groups <- list(
    associate = "Associated Researchers",
    postdoc   = "Postdocs",
    grad      = "Graduate students",
    undergrad = "Undergrad students",
    alumni    = "Alumni"
  )
  everyone <- d$people
  if (is.null(everyone)) everyone <- list()

  unknown <- setdiff(unique(vapply(everyone, function(p) p$group %||% "", "")), names(groups))
  if (length(unknown)) warning("Unknown group(s) in people.yml: ", paste(unknown, collapse = ", "))

  for (g in names(groups)) {
    members <- Filter(function(p) identical(p$group, g), everyone)
    if (length(members) == 0) next
    cat(sprintf("## %s\n\n", groups[[g]]))

    # People with a long "bio" get the wide layout, the rest get cards
    has_bio <- vapply(members, function(p) !is.null(p$bio), logical(1))
    for (p in members[has_bio]) cat(pi_html(p, "member-profile"), "\n")

    if (any(!has_bio)) {
      cls <- if (g == "alumni") "people-grid alumni-grid" else "people-grid"
      cat(sprintf('<div class="%s">\n', cls))
      cat(paste(vapply(members[!has_bio], card_html, ""), collapse = "\n"))
      cat("</div>\n\n")
    }
  }
}

`%||%` <- function(a, b) if (is.null(a)) b else a
