# Fixtures of track_edits(): a .docx of Pandoc whose parts get the XML of a test. No file of
# a person is in the tests.

edit_who <- list(author = "A. Author", date = "2027-01-15T00:00:00Z")

# One run with the text `x` and the format `format`, such as "<w:b/>".
run_xml <- function(x, format = "") {
  if (nzchar(format)) {
    format <- paste0("<w:rPr>", format, "</w:rPr>")
  }
  return(paste0(
    "<w:r>",
    format,
    "<w:t xml:space=\"preserve\">",
    x,
    "</w:t></w:r>"
  ))
}

w_p <- function(...) {
  return(paste0("<w:p>", ..., "</w:p>"))
}

# A tracked change `tag` of `author` around the runs `...`.
w_change <- function(tag, id, author, ...) {
  runs <- paste0(...)
  if (tag == "del") {
    runs <- gsub("(</?)w:t\\b", "\\1w:delText", runs, perl = TRUE)
  }
  return(paste0(
    "<w:",
    tag,
    " w:id=\"",
    id,
    "\" w:author=\"",
    author,
    "\" w:date=\"2026-05-05T10:00:00Z\">",
    runs,
    "</w:",
    tag,
    ">"
  ))
}

# Pandoc's .docx of an empty document with a footnote, once for each session.
blank_docx <- local({
  file <- NULL
  function() {
    skip_if_not(rmarkdown::pandoc_available())
    if (is.null(file) || !file.exists(file)) {
      md <- tempfile(fileext = ".md")
      file <<- tempfile("blank", fileext = ".docx")
      writeLines("Text.[^1]\n\n[^1]: NOTE", md)
      rmarkdown::pandoc_convert(md, to = "docx", output = file)
    }
    return(file)
  }
})

# The parts of the .docx `file`, as text.
docx_texts <- function(file) {
  names <- zip::zip_list(file)$filename
  folder <- withr::local_tempdir()
  parts <- styles_read_parts(file, names[!grepl("/$", names)], folder)
  is_xml <- grepl("\\.(xml|rels)$", names(parts))
  return(lapply(parts[is_xml], styles_text))
}

# Writes `texts`, a value of docx_texts(), to `file`.
write_texts <- function(texts, file) {
  bytes <- lapply(texts, function(x) return(charToRaw(enc2utf8(x))))
  styles_write_docx(bytes, file, withr::local_tempdir())
  return(invisible(file))
}

# A folder with coauthor.docx, whose body is `body`. `note` is the XML of the runs of its
# footnote, and `comments` that of the comments.
edit_case <- function(body, note = "", comments = NULL, env = parent.frame()) {
  folder <- withr::local_tempdir(.local_envir = env)
  texts <- docx_texts(blank_docx())
  document <- texts[["word/document.xml"]]
  texts[["word/document.xml"]] <- sub(
    "(?s)<w:body>.*?(<w:sectPr|</w:body>)",
    paste0("<w:body>", gsub("\\", "\\\\", body, fixed = TRUE), "\\1"),
    document,
    perl = TRUE
  )
  texts[["word/footnotes.xml"]] <- sub(
    "<w:r>\\s*<w:t[^>]*>NOTE</w:t>\\s*</w:r>",
    note,
    texts[["word/footnotes.xml"]],
    perl = TRUE
  )
  if (!is.null(comments)) {
    texts[["word/comments.xml"]] <- sub(
      "(?s)/>\\s*$|></w:comments>\\s*$",
      paste0(">", comments, "</w:comments>"),
      texts[["word/comments.xml"]],
      perl = TRUE
    )
  }
  write_texts(texts, file.path(folder, "coauthor.docx"))
  return(folder)
}

# One comment `id` of `author` with the text `text`.
w_comment <- function(id, text, author = "B. Bee", para = "") {
  return(paste0(
    "<w:comment w:id=\"",
    id,
    "\" w:author=\"",
    author,
    "\" w:date=\"2026-05-05T10:00:00Z\" w:initials=\"BB\"><w:p",
    para,
    "><w:r><w:annotationRef/></w:r>",
    run_xml(text),
    "</w:p></w:comment>"
  ))
}

# The runs `...` with the marks of the comment `id`.
w_commented <- function(id, ...) {
  at <- paste0(" w:id=\"", id, "\"/>")
  return(paste0(
    "<w:commentRangeStart",
    at,
    ...,
    "<w:commentRangeEnd",
    at,
    "<w:r><w:commentReference",
    at,
    "</w:r>"
  ))
}

# Runs track_edits() in `folder` with the lines `yaml`, and returns the path of the new file.
run_edits <- function(folder, yaml, author = edit_who$author) {
  writeLines(enc2utf8(yaml), file.path(folder, "edits.yml"), useBytes = TRUE)
  out <- file.path(folder, "edited.docx")
  unlink(out)
  track_edits(
    file.path(folder, "coauthor.docx"),
    file.path(folder, "edits.yml"),
    out,
    author,
    "2027-01-15"
  )
  return(out)
}

check_edits <- function(folder, author = edit_who$author) {
  return(check_tracked_edits(
    file.path(folder, "coauthor.docx"),
    file.path(folder, "edits.yml"),
    file.path(folder, "edited.docx"),
    author,
    "2027-01-15"
  ))
}

# The items of `find` and `replace` as YAML.
edit_yaml <- function(find, replace) {
  quoted <- function(x) return(paste0("'", gsub("'", "''", x), "'"))
  return(paste0("- find: ", quoted(find), "\n  replace: ", quoted(replace)))
}

# The body or the footnotes of `file` as a string without line breaks between elements.
part_string <- function(file, part = "word/document.xml") {
  return(node_strings(xml2::xml_root(xml2::read_xml(docx_texts(file)[[part]]))))
}

# The changes of `file` in the order of the text, as "ins A. Author: text".
listed_changes <- function(file, part = "word/document.xml") {
  doc <- xml2::read_xml(docx_texts(file)[[part]])
  nodes <- xml2::xml_find_all(doc, "//w:ins | //w:del")
  text <- vapply(
    nodes,
    function(n) {
      own <- xml2::xml_find_all(n, "w:r/*[self::w:t or self::w:delText]")
      return(paste(xml2::xml_text(own), collapse = ""))
    },
    character(1)
  )
  return(paste0(
    xml2::xml_name(nodes),
    " ",
    xml2::xml_attr(nodes, "author"),
    ": ",
    text,
    recycle0 = TRUE
  ))
}

# The text that Pandoc reads from `file` when it accepts or rejects each change.
pandoc_text <- function(file, changes) {
  out <- withr::local_tempfile(fileext = ".txt")
  rmarkdown::pandoc_convert(
    normalizePath(file),
    from = "docx",
    to = "plain",
    output = out,
    options = c(paste0("--track-changes=", changes), "--wrap=none")
  )
  return(readLines(out, encoding = "UTF-8"))
}

# The text of `file` after a person accepts each change, as Word shows it.
accepted <- function(file) {
  doc <- xml2::read_xml(docx_texts(file)[["word/document.xml"]])
  return(vapply(
    xml2::xml_find_all(doc, "//w:body/w:p"),
    visible_text,
    character(1)
  ))
}
