# The rule display_text_length: the words of the caption and the note of each table, and of
# the legend of each figure.

# The rule display_text_length. `table` and `figure` are the limits. One FAIL row for each
# display with more words. One PASS row with the longest text of each kind, when none has. One
# SKIP row without a .md file in the newest draft.
rule_display_text_length <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  table = 80L,
  figure = 100L
) {
  rule <- "display_text_length"
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  md <- do.call(manuscript_files, c(list(path, files), select))
  md <- md[grepl("\\.md$", md)]
  if (length(md) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      "there is no .md file of the newest draft, so there is no display to check"
    ))
  }
  texts <- do.call(
    rbind,
    lapply(md, function(f) return(display_texts(file.path(path, f), f)))
  )
  limit <- c(table = table, figure = figure)[texts$kind]
  count <- paste(texts$label, "has a text of", texts$words, "of", limit)
  over <- texts$words > limit
  if (any(over)) {
    detail <- paste0(texts$file, ": ", count, " words")[over]
    return(text_row(rule, "FAIL", texts$file[over], detail))
  }
  longest <- vapply(
    c("table", "figure"),
    function(kind) {
      i <- which(texts$kind == kind)
      if (length(i) == 0) {
        return(paste("no", kind, "has a caption"))
      }
      i <- i[which.max(texts$words[i])]
      return(paste0(
        "the longest ",
        kind,
        ": ",
        texts$file[i],
        ": ",
        count[i],
        " words"
      ))
    },
    character(1)
  )
  return(text_row(rule, "PASS", "", paste(longest, collapse = "; ")))
}

# The displays with a text in the .md file `path`: a data.frame with the file `file`, `kind`,
# "table" or "figure", the `label` and the number of `words`. An open note does not count.
#
# The note of a table counts with the caption of that table: the one of word_table(), or a
# caption directly above it that is not the caption of the table before. `above` is the row of
# such a caption, and `mine` that of the table before the paragraph. Each is 0 without a
# caption, and `mine` is NA after another paragraph.
display_texts <- function(path, file) {
  x <- blank_elements(manuscript_lines(path), "custom-style=\"Note\"")
  x <- join_blocks(blank_matches(x, open_note))
  out <- data.frame(
    file = character(0),
    kind = character(0),
    label = character(0),
    words = integer(0)
  )
  above <- 0L
  mine <- NA
  for (p in table_starts(paragraph_texts(x))) {
    if (startsWith(p, "|")) {
      mine <- above
      above <- 0L
      next
    }
    text <- display_text(p)
    if (text$note && mine %in% seq_len(nrow(out))) {
      out$words[mine] <- out$words[mine] + text$words
    } else if (!is.na(text$kind)) {
      out[nrow(out) + 1, ] <- c(list(file), text[c("kind", "label", "words")])
    }
    # A caption directly below a table without one is that of this table.
    takes <- text$own || (text$caption && !mine %in% 0L)
    above <- if (takes) nrow(out) else 0L
    mine <- NA
  }
  return(out)
}

# The paragraphs `p` without those that hold no text or only tags of a <div>, such as those of a
# landscape part, and with only the first line of each table. The second line of a table is a
# rule, so two tables with nothing between them are two.
table_starts <- function(p) {
  p <- p[!grepl("^(\\s|</?div[^>]*>)*$", p)]
  line <- startsWith(p, "|")
  rule <- grepl("^(\\| *:?-{2,}:? *)+\\|$", p)
  first <- !c(FALSE, line)[seq_along(p)] | c(rule, FALSE)[seq_along(p) + 1]
  return(p[!line | first])
}

# The paragraph `p` of display_texts() as a list: `kind`, NA when it is no text of a display,
# `label` and `words`; `note`, TRUE for the note of a table; `own`, TRUE for the caption of
# word_table(); and `caption`, TRUE for another caption that can stand above a table.
display_text <- function(p) {
  text <- gsub("<!--.*?-->", "", p, perl = TRUE)
  # As the text of an image, "Fig. 1. x" is a caption too.
  label <- read_caption(sub("^<div[^>]*>\\s*", "![", trimws(text)))$label
  text <- sub(
    "^<img(?=\\s)[^>]*?\\salt=\"([^\"]*)\".*$",
    "\\1",
    text,
    perl = TRUE
  )
  words <- word_counts(text)
  note <- startsWith(p, "<!-- table note -->")
  own <- startsWith(p, "<!-- table caption -->")
  is_image <- grepl("^(!\\[|<img\\s)", p)
  kind <- if (note || own) "table" else legend_kind(p, label, is_image, words)
  if (is.null(label)) {
    label <- paste0(
      "a ",
      kind,
      " without a ",
      if (note) "caption" else "number"
    )
  }
  return(list(
    kind = kind,
    label = label,
    words = words,
    note = note,
    own = own,
    caption = kind %in% "table" && !note && !is_image
  ))
}

# The kind of the paragraph `p` that is no text of word_table(): that of its label, or that of a
# legend without a number. Such a legend is a paragraph with a style for captions, or an image
# that stands alone and has a text. The file of an image of a table is such as tab_1_flow.png.
legend_kind <- function(p, label, is_image, words) {
  if (!is.null(label)) {
    return(if (grepl("Table", label)) "table" else "figure")
  }
  alone <- grepl("^<div[^>]*custom-style=\"[^\"]*Caption\"", p) ||
    (is_image && !nzchar(trimws(without_images(p))))
  if (!alone || words == 0) {
    return(NA_character_)
  }
  of_table <- grepl("^<div[^>]*Table|[/(\"](fake_data_)?tab_", p)
  return(if (of_table) "table" else "figure")
}

# The lines `x` with each caption and note of word_table(), and each paragraph with a style for
# captions, on one line. They can have more than one paragraph.
join_blocks <- function(x) {
  text <- paste(x, collapse = "\n")
  block <- paste0(
    commented_text,
    "|<div[^>]*custom-style=\"[^\"]*Caption\"[^>]*>.*?</div>"
  )
  at <- gregexpr(block, text, perl = TRUE)
  regmatches(text, at) <- lapply(
    regmatches(text, at),
    function(hits) return(gsub("\\s+", " ", hits))
  )
  return(strsplit(text, "\n", fixed = TRUE)[[1]])
}

# The check_params of display_text_length: stops on a limit that is no whole number. `entry`
# holds only the parameters that the project gives.
check_text_limits <- function(entry, rule, config) {
  for (kind in intersect(c("table", "figure"), names(entry))) {
    if (!is_whole_count(entry[[kind]])) {
      stop(
        config,
        ": rules: ",
        rule,
        ": ",
        kind,
        " MUST be a whole number of 1 or more.",
        call. = FALSE
      )
    }
  }
  return(entry)
}
