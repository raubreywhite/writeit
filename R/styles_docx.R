# make_styles_docx(): a Pandoc reference.docx with the styles of a
# coauthor's .docx. The style edits are the string edits of the source
# script, so word/styles.xml is the same, byte for byte.

# A <w:style> element, with its w:styleId in the first group.
styles_style_re <- "(?s)<w:style\\b[^>]*w:styleId=\"([^\"]+)\"[^>]*>.*?</w:style>"

# The style Table: its start tag, its body and its end tag.
styles_table_re <- paste0(
  "(?s)(<w:style\\b[^>]*w:styleId=\"Table\"[^>]*>)(.*?)(</w:style>)"
)

# The six borders of each table cell: single, size 4, colour 000000.
styles_borders <- paste0(
  "<w:tblBorders>",
  paste0(
    "<w:",
    c("top", "left", "bottom", "right", "insideH", "insideV"),
    " w:val=\"single\" w:sz=\"4\" w:space=\"0\" w:color=\"000000\"/>",
    collapse = ""
  ),
  "</w:tblBorders>"
)

# The character style Note: red text for an open note to a coauthor.
styles_note <- paste0(
  "<w:style w:type=\"character\" w:customStyle=\"1\" w:styleId=\"Note\">",
  "<w:name w:val=\"Note\"/><w:rPr><w:color w:val=\"FF0000\"/></w:rPr>",
  "</w:style>"
)

#' Write a Word reference file with a coauthor's styles
#'
#' `make_styles_docx()` writes a Pandoc `reference.docx` that carries the
#' styles, theme and fonts of the coauthor's `.docx` file `coauthor`. It
#' starts from Pandoc's own `reference.docx`, so it carries no tracked change
#' of the coauthor file.
#'
#' The steps, in order:
#' 1. Pandoc's own `reference.docx` is the base. Each part keeps its place in
#'    the member order of the base.
#' 2. `word/styles.xml` comes from `coauthor`. `word/theme/theme1.xml` and
#'    `word/fontTable.xml` come from `coauthor` when it has them.
#' 3. Each Pandoc style that `coauthor` lacks is added, such as `Table`,
#'    `Compact` and the caption styles.
#' 4. The text of the style `Table` is 9 pt. Each cell of the style `Table`
#'    gets six thin black borders: top, left, bottom, right, inside
#'    horizontal and inside vertical.
#' 5. The character style `Note`, with red text, is added when `coauthor`
#'    has no style `Note`. Write an open note to a coauthor as
#'    `[NOTE: ...]{custom-style="Note"}`.
#' 6. A font table that embeds fonts is replaced by the font table of
#'    Pandoc, because the relationships of the embedded fonts are not copied.
#' 7. Each `.xml` and `.rels` part MUST parse as XML with no warning. Else
#'    the function stops with an error that names the part, and writes no
#'    file.
#'
#' Pandoc comes from `rmarkdown::pandoc_exec()` when rmarkdown finds it, as
#' in RStudio, and else from `quarto pandoc`.
#'
#' @param coauthor The path of the coauthor's `.docx` file. It MUST hold
#'   `word/styles.xml`.
#' @param out The path of the `.docx` file to write. Its folder is created.
#' @return `out`, invisibly.
#' @examples
#' \dontrun{
#' make_styles_docx("coauthor.docx", "manuscript/reference.docx")
#' }
#' @export
make_styles_docx <- function(coauthor, out) {
  if (!is_one_string(coauthor) || !file.exists(coauthor)) {
    stop("`coauthor` must be the path of one existing file.", call. = FALSE)
  }
  if (!is_one_string(out)) {
    stop("`out` must be one string.", call. = FALSE)
  }
  tmp <- tempfile("styles_docx")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  base <- file.path(tmp, "default.docx")
  styles_pandoc_reference(base)
  # Step 1: the parts of the base, in its member order. A folder entry is
  # not a part.
  names <- zip::zip_list(base)$filename
  names <- names[!grepl("/$", names)]
  parts <- styles_read_parts(base, names, file.path(tmp, "base"))
  pandoc_fonts <- parts[["word/fontTable.xml"]]
  # Step 2: the coauthor's theme, font table and styles.
  co_names <- zip::zip_list(coauthor)$filename
  co_take <- intersect(
    c("word/theme/theme1.xml", "word/fontTable.xml"),
    co_names
  )
  co <- styles_read_parts(
    coauthor,
    c(co_take, "word/styles.xml"),
    file.path(tmp, "coauthor")
  )
  for (n in co_take) {
    parts[[n]] <- co[[n]]
  }
  styles <- styles_edit(
    styles_text(co[["word/styles.xml"]]),
    styles_text(parts[["word/styles.xml"]])
  )
  parts[["word/styles.xml"]] <- charToRaw(enc2utf8(styles))
  # Step 6: a font table that embeds fonts points at relationships that the
  # file does not carry.
  fonts <- parts[["word/fontTable.xml"]]
  if (!is.null(fonts) && length(grepRaw("r:id", fonts, fixed = TRUE)) > 0) {
    parts[["word/fontTable.xml"]] <- pandoc_fonts
  }
  # Step 7: each .xml and .rels part parses, before anything is written.
  for (n in names(parts)) {
    if (grepl("\\.(xml|rels)$", n)) {
      styles_check_xml(n, parts[[n]])
    }
  }
  # Step 8: the parts, in the member order of the base.
  styles_write_docx(parts, out, file.path(tmp, "out"))
  return(invisible(out))
}

# The coauthor's styles text `styles` with steps 3 to 5 of
# make_styles_docx(): the styles of Pandoc's styles text `pandoc_styles`
# that it lacks, the style Table at 9 pt with full borders, and the style
# Note.
styles_edit <- function(styles, pandoc_styles) {
  # Step 3: the Pandoc styles that the coauthor file lacks.
  have <- styles_ids(styles)
  m <- gregexpr(styles_style_re, pandoc_styles, perl = TRUE)
  add <- regmatches(pandoc_styles, m)[[1]]
  add <- add[!styles_ids_of(pandoc_styles, m) %in% have]
  styles <- styles_replace_all(
    styles,
    "</w:styles>",
    paste0(paste(add, collapse = ""), "</w:styles>")
  )
  # Step 4: the style Table, 9 pt with full borders.
  styles <- styles_table(styles)
  # Step 5: the style Note.
  if (!grepl("w:styleId=\"Note\"", styles, fixed = TRUE)) {
    styles <- styles_replace_all(
      styles,
      "</w:styles>",
      paste0(styles_note, "</w:styles>")
    )
  }
  return(styles)
}

# Writes the parts `parts` (raw bytes, named by member) to the zip file
# `out`, in their order, through the folder `root`. The folder of `out` is
# created.
styles_write_docx <- function(parts, out, root) {
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  target <- file.path(normalizePath(dirname(out)), basename(out))
  for (n in names(parts)) {
    dir.create(
      dirname(file.path(root, n)),
      recursive = TRUE,
      showWarnings = FALSE
    )
    writeBin(parts[[n]], file.path(root, n))
  }
  zip::zip(target, names(parts), root = root, mode = "mirror")
  return(invisible(out))
}

# Writes Pandoc's own reference.docx to `file`. Pandoc comes from
# rmarkdown::pandoc_exec() when rmarkdown finds it, and else from `quarto
# pandoc`, in the order of checklist_docx(). Stops when neither is there.
styles_pandoc_reference <- function(file) {
  args <- c(
    "-o",
    shQuote(file),
    "--print-default-data-file",
    "reference.docx"
  )
  if (
    requireNamespace("rmarkdown", quietly = TRUE) &&
      rmarkdown::pandoc_available()
  ) {
    status <- system2(rmarkdown::pandoc_exec(), args)
  } else {
    quarto <- Sys.which("quarto")
    if (!nzchar(quarto)) {
      stop(
        "make_styles_docx() needs Pandoc to read its own reference.docx. ",
        "Install the package rmarkdown and Pandoc, or Quarto.",
        call. = FALSE
      )
    }
    status <- system2(quarto, c("pandoc", args))
  }
  if (!identical(as.integer(status), 0L) || !file.exists(file)) {
    stop("Pandoc failed to write its own reference.docx.", call. = FALSE)
  }
  return(invisible(file))
}

# The raw bytes of the members `names` of the zip file `zip`, named by
# member, unpacked under the folder `dir`.
styles_read_parts <- function(zip, names, dir) {
  zip::unzip(zip, files = names, exdir = dir)
  parts <- lapply(names, function(n) {
    f <- file.path(dir, n)
    return(readBin(f, "raw", file.size(f)))
  })
  names(parts) <- names
  return(parts)
}

# The raw bytes `x` as one UTF-8 string.
styles_text <- function(x) {
  s <- rawToChar(x)
  Encoding(s) <- "UTF-8"
  return(s)
}

# The w:styleId of each match `m` of styles_style_re in `x`.
styles_ids_of <- function(x, m) {
  m <- m[[1]]
  if (m[1] == -1) {
    return(character(0))
  }
  start <- attr(m, "capture.start")[, 1]
  len <- attr(m, "capture.length")[, 1]
  return(substring(x, start, start + len - 1))
}

# The w:styleId of each <w:style> in the styles text `x`.
styles_ids <- function(x) {
  return(styles_ids_of(x, gregexpr(styles_style_re, x, perl = TRUE)))
}

# `x` with each `old` replaced by `new`, both taken literally, as Python's
# str.replace().
styles_replace_all <- function(x, old, new) {
  m <- gregexpr(old, x, fixed = TRUE)
  regmatches(x, m) <- list(rep(new, sum(m[[1]] > 0)))
  return(x)
}

# The text `x` with `new` in place of the characters `start` to `end`.
styles_splice <- function(x, start, end, new) {
  return(paste0(
    substr(x, 1, start - 1),
    new,
    substr(x, end + 1, nchar(x))
  ))
}

# The styles text `x` with the style Table at 9 pt and with full borders,
# as the source script edits it. Without a style Table, `x` is unchanged.
styles_table <- function(x) {
  m <- regexpr(styles_table_re, x, perl = TRUE)
  if (m == -1) {
    return(x)
  }
  b_start <- attr(m, "capture.start")[1, 2]
  b_end <- b_start + attr(m, "capture.length")[1, 2] - 1
  body <- substr(x, b_start, b_end)
  size <- "<w:sz w:val=\"18\"/><w:szCs w:val=\"18\"/>"
  r <- regexpr("<w:rPr>", body, fixed = TRUE)
  body <- if (r > 0) {
    styles_splice(body, r, r + 6, paste0("<w:rPr>", size))
  } else {
    paste0(body, "<w:rPr>", size, "</w:rPr>")
  }
  body <- styles_borders_in(body)
  return(styles_splice(x, b_start, b_end, body))
}

# The body `body` of the style Table with its borders replaced by
# styles_borders. They go in the first <w:tblPr>, before any shd,
# tblLayout, tblCellMar or tblLook. Without a <w:tblPr>, a new one goes
# after the first of qFormat, unhideWhenUsed or basedOn. With none of the
# three, no borders are added, as in the source script.
styles_borders_in <- function(body) {
  body <- gsub("(?s)<w:tblBorders>.*?</w:tblBorders>", "", body, perl = TRUE)
  tp <- regexpr("(?s)<w:tblPr>(.*?)</w:tblPr>", body, perl = TRUE)
  if (tp > 0) {
    i_start <- attr(tp, "capture.start")[1, 1]
    i_end <- i_start + attr(tp, "capture.length")[1, 1] - 1
    inner <- substr(body, i_start, i_end)
    later <- regexpr(
      "<w:(shd|tblLayout|tblCellMar|tblLook)\\b",
      inner,
      perl = TRUE
    )
    cut <- if (later > 0) later - 1 else nchar(inner)
    inner <- paste0(
      substr(inner, 1, cut),
      styles_borders,
      substr(inner, cut + 1, nchar(inner))
    )
    return(styles_splice(body, i_start, i_end, inner))
  }
  a <- regexpr(
    "(<w:qFormat\\s*/>|<w:unhideWhenUsed\\s*/>|<w:basedOn[^>]*/>)",
    body,
    perl = TRUE
  )
  if (a == -1) {
    return(body)
  }
  end <- a + attr(a, "match.length") - 1
  return(styles_splice(
    body,
    end + 1,
    end,
    paste0("<w:tblPr>", styles_borders, "</w:tblPr>")
  ))
}

# Stops with an error that names the part `name` when its raw bytes `bytes`
# do not parse as XML. An xml2 warning, such as an undeclared namespace
# prefix, also stops: the source's parser refuses such a part.
styles_check_xml <- function(name, bytes) {
  bad <- FALSE
  tryCatch(
    withCallingHandlers(
      xml2::read_xml(bytes),
      warning = function(w) {
        bad <<- TRUE
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      bad <<- TRUE
      return(invisible(NULL))
    }
  )
  if (bad) {
    stop(
      "make_styles_docx() wrote no file: the part ",
      name,
      " is not well-formed XML.",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}
