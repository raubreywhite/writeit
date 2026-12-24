# The fixtures of the page tests: Word files that Pandoc writes and finish_docx() completes, and
# their pages in LibreOffice.

skip_without_pages <- function() {
  skip_if_not(has_pandoc(), "Pandoc is not there")
  absent <- page_programs[!nzchar(Sys.which(page_programs))]
  return(skip_if(
    length(absent) > 0,
    paste(paste(absent, collapse = " and "), "not on the PATH")
  ))
}

# The .docx `file` with the Markdown lines `lines`, in the font `font`. Each computer has Arial
# or a font with the same widths. The image a.png is beside the file. With `finish` FALSE,
# finish_docx() does not run.
page_docx <- function(file, lines, font = "Arial", finish = TRUE) {
  folder <- dirname(file)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file.path(folder, "a.png"))) {
    write_image(folder, "a.png")
  }
  source <- withr::local_tempfile(tmpdir = folder, fileext = ".md")
  writeLines(lines, source, useBytes = TRUE)
  withr::with_dir(folder, {
    rmarkdown::pandoc_convert(
      basename(source),
      to = "docx",
      output = basename(file)
    )
  })
  if (finish) {
    finish_docx(file, file.path(folder, "reference.docx"))
  }
  return(change_part(file, "word/theme/theme1.xml", function(x) {
    return(gsub(
      "<a:latin typeface=\"[^\"]*\"",
      paste0("<a:latin typeface=\"", font, "\""),
      x
    ))
  }))
}

# The .docx `file` with its part `part` changed by the function `fn` of its text.
change_part <- function(file, part, fn) {
  parts <- all_parts(file)
  new <- fn(styles_text(parts[[part]]))
  parts[[part]] <- charToRaw(enc2utf8(new))
  styles_write_docx(parts, file, tempfile())
  return(invisible(file))
}

# The Markdown lines of a table of word_table() with `rows` rows, the caption `caption` and the
# note `note`.
table_lines <- function(
  caption = "**Table 1.** Made up.",
  rows = 3,
  note = NULL,
  ...
) {
  x <- data.frame(
    Row = paste("Row", seq_len(rows)),
    Count = as.character(100 + seq_len(rows))
  )
  tab <- table_parts(x, caption, note, NULL, NULL, NULL)
  return(c("", word_lines(tab, page_room(a4_page), ...), ""))
}
figure_lines <- function(caption = "Figure 1. Made up.", size = "2in") {
  return(c("", paste0("![", caption, "](a.png){width=", size, "}"), ""))
}

# The words of the pages of the .docx `file`, as pdf_words() gives them.
docx_words <- function(file) {
  folder <- withr::local_tempdir()
  pdf <- write_pdf(read_docx(file, folder), folder, 120)
  return(pdf_words(pdf, folder, 120))
}
