# The rule document_sections: the headings and the word limits that the config file gives
# for each document of a draft.

# The rule document_sections. `documents` is a map from the stem of a .qmd file to a map with
# `total` and `sections`, as check_documents_param() leaves it. The rule reads
# resources/<stem>.md of the newest draft.
#
# One FAIL row for each fault of document_faults(). The first row of a document also holds
# the counts of its named sections. One PASS row holds the counts of each document without a
# fault, and names each listed document that is not in the draft. A PASS row without a
# listed document, and a SKIP row without a draft.
rule_document_sections <- function(
  path,
  files,
  manual = "manuscript/manual",
  manual_pattern = text_manual_pattern,
  si_pattern = "_si\\.docx$",
  built_md = text_built_md,
  rendered = TRUE,
  documents = character(0)
) {
  rule <- "document_sections"
  documents <- listed_documents(documents)
  if (length(documents) == 0) {
    return(text_row(rule, "PASS", "", "no document has a list of sections"))
  }
  select <- list(manual, manual_pattern, si_pattern, built_md, rendered)
  md <- do.call(manuscript_files, c(list(path, files), select))
  md <- md[grepl("\\.md$", md)]
  if (length(md) == 0) {
    return(text_row(
      rule,
      "SKIP",
      "",
      "there is no .md file of the newest draft, so there is no section to check"
    ))
  }
  md <- md[basename(dirname(md)) == built_resources]
  file <- md[match(names(documents), sub("\\.md$", "", basename(md)))]
  out <- list(text_row(rule, "FAIL", character(0), character(0)))
  good <- character(0)
  for (i in which(!is.na(file))) {
    found <- document_faults(
      counted_lines(file.path(path, file[i])),
      documents[[i]],
      has_title(file.path(path, file[i]))
    )
    name <- names(documents)[i]
    counts <- paste0(name, ": ", paste(found$counts, collapse = ", "))
    if (length(found$faults) == 0) {
      good <- c(good, counts)
      next
    }
    detail <- paste0(name, ": ", found$faults)
    if (length(found$counts) > 0) {
      detail[1] <- paste0(detail[1], ". The counts of ", counts)
    }
    out[[length(out) + 1]] <- text_row(
      rule,
      "FAIL",
      rep(file[i], length(detail)),
      detail
    )
  }
  absent <- names(documents)[is.na(file)]
  good <- c(good, paste0("no ", absent, " in the draft", recycle0 = TRUE))
  if (length(good) > 0) {
    out[[length(out) + 1]] <- text_row(
      rule,
      "PASS",
      "",
      paste(good, collapse = "; ")
    )
  }
  return(do.call(rbind, out))
}

# The documents of `documents` with a section.
listed_documents <- function(documents) {
  has <- vapply(
    documents,
    function(d) return(length(d$sections) > 0),
    logical(1)
  )
  return(documents[has])
}

# TRUE when Quarto writes a title as the first heading of the .md file `file`: the header of
# its .qmd has a title for the format gfm, and it is not empty. Quarto writes no heading for a
# title that is only an HTML comment. A title of `format: docx:` and the title of an author are
# none.
has_title <- function(file) {
  qmd <- sub("\\.md$", ".qmd", file)
  lines <- if (file.exists(qmd)) {
    readLines(qmd, warn = FALSE, encoding = "UTF-8")
  }
  ends <- grep("^(---|\\.\\.\\.)\\s*$", lines)
  if (length(ends) < 2) {
    return(FALSE)
  }
  text <- paste(lines[seq(ends[1] + 1L, ends[2])], collapse = "\n")
  # Quarto reported a header that is no YAML at the render.
  header <- tryCatch(
    yaml::yaml.load(sub("(---|\\.\\.\\.)\\s*$", "", text)),
    error = function(e) return(NULL)
  )
  if (!is.list(header)) {
    return(FALSE)
  }
  title <- header[["title"]]
  if (is.list(header[["format"]]) && is.list(header[["format"]][["gfm"]])) {
    title <- c(header[["format"]][["gfm"]][["title"]], title)[1]
  }
  title <- gsub("(?s)<!--.*?-->", "", title, perl = TRUE)
  return(any(nzchar(trimws(title))))
}

# The faults and the counts of one document, two character vectors. `x` is the value of
# counted_lines(), `entry` its entry of the config file and `titled` that of has_title().
document_faults <- function(x, entry, titled) {
  start <- first_section(x, entry$sections, titled)
  body <- seq_along(x$words) >= start
  out <- section_faults(x, entry$sections, body, character(0))
  total <- out$total
  if (length(entry$total) > 0) {
    text <- count_text("total", total, entry$total)
    out$counts <- c(out$counts, text)
    if (total > entry$total) {
      out$faults <- c(
        out$faults,
        paste0(text, " words, which is more than the limit")
      )
    }
  }
  return(out[c("faults", "counts")])
}

# The first line of `x` below its title. With `titled`, the title is the first heading of the
# file, whatever its words are. Without it, the first heading at level 1 is the title when each
# other heading is below it and the list `sections` does not name it, such as a title that a
# person typed.
first_section <- function(x, sections, titled) {
  if (titled) {
    title <- which(!is.na(x$raw_level))[1]
    return(if (x$raw_level[title] %in% 1) title + 1L else 1L)
  }
  at <- which(!is.na(x$level))
  if (length(at) == 0 || x$level[at[1]] > 1) {
    return(1L)
  }
  typed <- length(at) > 1 &&
    all(x$level[at[-1]] > 1) &&
    !heading_key(x$heading[at[1]]) %in% heading_key(names(sections))
  return(if (typed) at[1] + 1L else 1L)
}

# The faults and the counts of the map `sections`, and `total`, the sum of its counts, for the
# headings in the lines `inside`, a logical vector. `above` holds the names of the sections
# above. The headings of a level are the highest ones in `inside`. A section with a heading
# that is there twice is all its parts.
section_faults <- function(x, sections, inside, above) {
  faults <- counts <- character(0)
  total <- 0L
  is_heading <- inside & !is.na(x$level)
  top <- is_heading & x$level == min(x$level[is_heading], 7L)
  keys <- heading_key(x$heading)
  last <- list(line = 0L, name = "")
  for (i in seq_along(sections)) {
    rules <- sections[[i]]
    name <- paste(c(above, names(sections)[i]), collapse = " > ")
    at <- which(top & keys %in% heading_key(names(sections)[i]))
    mine <- inside & section_of(x$level, at)
    n <- sum(x$words[mine & !x$ref])
    total <- total + n
    text <- count_text(name, n, rules$max)
    is_text <- mine & is.na(x$level)
    # The reference list is the text of its own section, and of no other one.
    own_ref <- any(x$ref[at])
    wrong <- section_wrong(
      at,
      sum(x$text[mine & (!x$ref | own_ref)]),
      last,
      length(rules$max) > 0 && n > rules$max
    )
    faults <- c(faults, paste0(text, " words, ", wrong, recycle0 = TRUE))
    if (length(at) > 0) {
      counts <- c(counts, text)
      if (at[1] > last$line) {
        last <- list(line = at[1], name = names(sections)[i])
      }
    }
    below <- section_faults(
      x,
      rules$sections,
      mine & !seq_along(mine) %in% at,
      c(above, names(sections)[i])
    )
    faults <- c(faults, below$faults)
    counts <- c(counts, below$counts)
  }
  return(list(faults = faults, counts = counts, total = total))
}

# What is wrong with a section whose headings are on the lines `at`. `n_text` is its number of
# words that are no words of a heading. `last` is the last section that is in order, with its
# `line` and its `name`. `over` is TRUE for a section over its limit.
section_wrong <- function(at, n_text, last, over) {
  if (length(at) == 0) {
    return("but the section is missing")
  }
  return(c(
    if (length(at) > 1) paste("but the section is there", length(at), "times"),
    if (n_text == 0) "but the section has no text",
    if (at[1] < last$line) {
      paste0("but the section stands before ", last$name, ", not after it")
    },
    if (over) "which is more than the limit"
  ))
}

# TRUE for each line of the sections whose headings are on the lines `at`: from the heading
# to the next one of the same or a higher level. `level` is NA for a line without a heading.
section_of <- function(level, at) {
  lines <- seq_along(level)
  mine <- rep(FALSE, length(level))
  for (s in at) {
    end <- lines[lines > s & !is.na(level) & level <= level[s]]
    mine[lines >= s & lines < min(end, length(level) + 1L)] <- TRUE
  }
  return(mine)
}

# "Methods 862 of 1000", or "Methods 862" without a limit.
count_text <- function(name, n, limit) {
  return(paste0(
    name,
    " ",
    n,
    if (length(limit) > 0) paste(" of", format(limit, scientific = FALSE))
  ))
}

# The check_params of document_sections: stops on a wrong map `documents`, with the place in
# the config file `config`.
check_documents_param <- function(entry, rule, config) {
  documents <- entry[["documents"]]
  where <- paste0(config, ": rules: ", rule, ": documents")
  check_section_map(documents, where, "the names of the documents")
  for (i in seq_along(documents)) {
    here <- paste0(where, ": ", names(documents)[i])
    if (grepl("\\.(qmd|md|docx)$", names(documents)[i])) {
      stop(
        here,
        " MUST be the name of the file without its extension, such as ",
        "manuscript.",
        call. = FALSE
      )
    }
    check_section_rules(documents[[i]], here, "total")
    document <- documents[[i]]
    if (length(document$total) > 0 && length(document$sections) == 0) {
      stop(
        here,
        ": total is the sum of the counts of the named sections, so it needs ",
        "sections.",
        call. = FALSE
      )
    }
  }
  return(entry)
}

# Stops unless `x` is NULL or a map. `what` names its keys.
check_section_map <- function(x, where, what) {
  if (length(x) == 0 && (is.null(x) || is.list(x))) {
    return(invisible(NULL))
  }
  if (!is.list(x) || is.null(names(x)) || !all(nzchar(trimws(names(x))))) {
    stop(where, " MUST be a map. Its keys are ", what, ".", call. = FALSE)
  }
  return(invisible(NULL))
}

# Stops unless `x` is NULL or a map with the keys `limit`, "max" or "total", and sections.
check_section_rules <- function(x, where, limit) {
  keys <- c(limit, "sections")
  check_section_map(x, where, paste(limit, "and sections"))
  unknown <- setdiff(names(x), keys)
  if (length(unknown) > 0) {
    stop(
      where,
      ": the key ",
      unknown[1],
      " is not known. The keys are ",
      limit,
      " and sections.",
      call. = FALSE
    )
  }
  if (limit %in% names(x) && !is_whole_count(x[[limit]])) {
    stop(
      where,
      ": ",
      limit,
      " is ",
      if (is.null(x[[limit]])) {
        "null"
      } else {
        paste(unlist(x[[limit]]), collapse = " ")
      },
      ", and it MUST be a whole number of 1 or more.",
      call. = FALSE
    )
  }
  sections <- x[["sections"]]
  where <- paste0(where, ": sections")
  check_section_map(sections, where, "the headings of the sections")
  key <- heading_key(names(sections))
  twice <- anyDuplicated(key)
  if (twice > 0) {
    stop(
      where,
      ": the heading ",
      names(sections)[twice],
      " is there twice. Capitals, a number in front and emphasis do not count.",
      call. = FALSE
    )
  }
  for (i in seq_along(sections)) {
    here <- paste0(where, ": ", names(sections)[i])
    check_section_rules(sections[[i]], here, "max")
  }
  return(invisible(NULL))
}

# TRUE when `x` is one whole number of 1 or more.
is_whole_count <- function(x) {
  return(
    is.numeric(x) &&
      length(x) == 1 &&
      is.finite(x) &&
      x >= 1 &&
      x == round(x)
  )
}
