# The rules word_pages and word_pages_font: the pages of the Word files of the newest draft, as
# LibreOffice shows them. A number that is split over lines, a word outside the margins, a
# blank page, and two displays on one page that follow each other.
#
# word_places.R finds the place of each word of the .docx on the pages, and word_fonts.R tells
# which font LibreOffice used.

# The programs that the two rules need. The last three are in the package poppler-utils.
page_programs <- c("soffice", "pdftotext", "pdffonts", "pdftoppm")

# The rule word_pages. Each program gets `seconds` seconds for each file.
#
# One FAIL row for each finding that holds in the font of the document. One SKIP row for each
# file whose pages were not all read, with the reason. One PASS row with the number of pages when
# there is neither. One SKIP row without a draft, without a Word file of the draft and without a
# program.
rule_word_pages <- function(
  path,
  files,
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  seconds = 120L
) {
  rule <- "word_pages"
  got <- draft_pages(path, drafts, draft_pattern, seconds)
  if (!is.null(got$skip)) {
    return(handover_row(rule, "SKIP", "", got$skip))
  }
  found <- got$found[!got$found$font, ]
  # A damaged file has its FAIL already.
  damaged <- vapply(
    got$pages,
    function(x) return(isTRUE(x$damaged)),
    logical(1)
  )
  rows <- rbind(
    handover_row(rule, "FAIL", found$file, found$detail),
    unread_pages(rule, got$pages[!damaged])
  )
  if (nrow(rows) > 0) {
    return(with_other_files(rows, got$pages))
  }
  left <- sum(got$found$font)
  notes <- unlist(lapply(names(got$pages), function(f) {
    note <- c(got$pages[[f]]$note, got$pages[[f]]$lost)
    return(paste0(f, ": ", note[nzchar(note)], recycle0 = TRUE))
  }))
  read <- paste0(
    "pages read: ",
    sum(vapply(got$pages, function(x) return(x$count), numeric(1))),
    " of ",
    paste(basename(names(got$pages)), collapse = ", "),
    if (left > 0) paste0(". Findings left to word_pages_font: ", left)
  )
  return(handover_row(
    rule,
    "PASS",
    "",
    paste(c(read, notes), collapse = ". ")
  ))
}

# The rule word_pages_font: the findings of word_pages that can come from the font which
# LibreOffice took for one that this computer does not have. checkit gives each finding of a
# rule the level of the rule, so these need a rule of their own, at the level warn.
rule_word_pages_font <- function(
  path,
  files,
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  seconds = 120L
) {
  rule <- "word_pages_font"
  got <- draft_pages(path, drafts, draft_pattern, seconds)
  if (!is.null(got$skip)) {
    return(handover_row(rule, "SKIP", "", got$skip))
  }
  found <- got$found[got$found$font, ]
  rows <- rbind(
    handover_row(rule, "FAIL", found$file, found$detail),
    unread_pages(rule, got$pages)
  )
  if (nrow(rows) == 0) {
    rows <- handover_row(rule, "PASS", "", pass_word_pages_font)
  }
  return(with_other_files(rows, got$pages))
}

pass_word_pages_font <-
  "no finding of word_pages depends on a font that this computer does not have"

# The rows `rows` of a rule, of which the first one also names each other file of `pages` that
# was not checked as a whole: its reason, and each table with a cell that no page shows.
with_other_files <- function(rows, pages) {
  notes <- unlist(lapply(setdiff(names(pages), rows$path[1]), function(f) {
    return(paste0(
      f,
      ": ",
      c(
        paste0(unread_text, pages[[f]]$problem, recycle0 = TRUE),
        pages[[f]]$lost
      ),
      recycle0 = TRUE
    ))
  }))
  rows$detail[1] <- paste(c(rows$detail[1], notes), collapse = ". ")
  return(rows)
}

unread_text <- "its pages were not all read, because "

# One SKIP row of the rule `rule` for each file of `pages` whose pages were not all read.
unread_pages <- function(rule, pages) {
  problem <- unlist(lapply(pages, function(x) return(x$problem)))
  return(handover_row(
    rule,
    "SKIP",
    as.character(names(problem)),
    paste0(
      names(problem),
      ": ",
      unread_text,
      problem,
      recycle0 = TRUE
    )
  ))
}

# The pages of the newest draft: `skip`, the reason of a SKIP row, or `pages`, a list with the
# value of read_pages() for each Word file, named by the file, and `found`, a data.frame with
# `file`, `detail` and `font`, TRUE for a finding that can come from another font.
draft_pages <- function(path, drafts, draft_pattern, seconds) {
  draft <- newest_draft(path, drafts, draft_pattern)$folder
  if (is.null(draft)) {
    return(list(skip = "there is no draft"))
  }
  docx <- draft_word_files(file.path(path, draft))
  if (length(docx) == 0) {
    return(list(skip = paste(draft, "has no Word file of render_built()")))
  }
  absent <- page_programs[!nzchar(Sys.which(page_programs))]
  if (length(absent) > 0) {
    return(list(
      skip = paste0(
        "no page was read, because ",
        paste(absent, collapse = " and "),
        if (length(absent) == 1) " is" else " are",
        " not on the PATH. Install LibreOffice for soffice, and poppler-utils ",
        "for the others"
      )
    ))
  }
  names <- paste0(draft, "/", docx)
  pages <- lapply(file.path(path, draft, docx), function(file) {
    return(cached_read(
      paste("pages", seconds),
      file,
      function() return(read_pages(file, seconds)),
      keep = function(x) return(is.null(x$problem))
    ))
  })
  names(pages) <- names
  found <- Map(
    function(name, x) {
      return(data.frame(
        file = rep(name, nrow(x$found)),
        detail = paste0(name, ": ", x$found$detail, recycle0 = TRUE),
        font = x$found$font
      ))
    },
    names,
    pages
  )
  return(list(pages = pages, found = do.call(rbind, unname(found))))
}

# The names of the Word files that render_built() and make_checklists() write in the draft
# folder `built`. A file of a coauthor has another name.
draft_word_files <- function(built) {
  top <- top_files(built)
  stems <- sub(
    "\\.qmd$",
    "",
    qmd_files(file.path(built, built_resources)),
    ignore.case = TRUE
  )
  own <- top %in% paste0(stems, ".docx", recycle0 = TRUE)
  return(top[own | grepl(checklist_docx_pattern, top)])
}

# The pages of the .docx file `file`, which does not change:
# - `count`: their number.
# - `found`: a data.frame with `detail` and `font`, TRUE for a finding that can come from
#   another font.
# - `note`: what a PASS line says on the fonts, and `lost`, on each table with a cell that no
#   page shows. `detail` has both too.
# - `problem`: the reason why not each page was read, or NULL. `damaged` is TRUE when R cannot
#   read the file, which is a finding too.
read_pages <- function(file, seconds) {
  none <- data.frame(detail = character(0), font = logical(0))
  out <- list(count = 0, found = none, note = character(0))
  folder <- tempfile("writeit_pages")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  docx <- tryCatch(read_docx(file, folder), error = function(e) return(NULL))
  if (is.null(docx)) {
    out$found <- data.frame(
      detail = "R cannot read it, because it is not a whole .docx file",
      font = FALSE
    )
    out$damaged <- TRUE
    out$problem <- "it is not a whole .docx file"
    return(out)
  }
  # Each error of a program or of its files is a reason, and no page counts as read.
  return(tryCatch(
    checked_pages_of(docx, folder, seconds),
    error = function(e) return(c(out, list(problem = conditionMessage(e))))
  ))
}

# The value of read_pages() for `docx`, a value of read_docx(). Stops when a page is not read.
checked_pages_of <- function(docx, folder, seconds) {
  pdf <- write_pdf(docx, folder, seconds)
  text <- pdf_words(pdf, folder, seconds)
  images <- page_images(pdf, folder, nrow(text$pages), seconds)
  fonts <- docx_fonts(docx)
  states <- font_states(
    unique(fonts$font),
    pdf_fonts(pdf, folder, nrow(text$words), seconds)
  )
  units <- place_units(body_units(docx$body, docx$styles), text$words)
  units$fonts <- unname(split(fonts$font, factor(fonts$id, units$id)))
  lost <- lost_cells(units)
  found <- rbind(
    split_numbers(units, text$words),
    outside_words(units, text),
    blank_pages(images, text$pages, units, main_font(units, fonts)),
    shared_pages(units, text$words)
  )
  other <- states$font[states$state == "other"]
  by_font <- vapply(
    found$fonts,
    function(f) return(any(f %in% other)),
    logical(1)
  )
  notes <- vapply(
    found$fonts,
    function(f) {
      note <- c(font_note(f, states), lost)
      return(paste0(". ", note[nzchar(note)], recycle0 = TRUE, collapse = ""))
    },
    character(1)
  )
  return(list(
    count = nrow(text$pages),
    found = data.frame(
      detail = paste0(
        found$detail,
        notes,
        recycle0 = TRUE
      ),
      font = as.logical(found$depends & by_font)
    ),
    note = font_note(states$font, states),
    lost = lost
  ))
}

# The .docx `file`, read through the folder `folder`: `parts`, its parts, `body` and `styles`.
# Stops when the text, the styles, the theme, a header or a footer is no XML.
read_docx <- function(file, folder) {
  names <- zip::zip_list(file)$filename
  parts <- styles_read_parts(
    file,
    names[!grepl("/$", names)],
    file.path(folder, "parts")
  )
  stopifnot("word/document.xml" %in% names)
  body <- xml2::xml_find_first(
    read_part(parts[["word/document.xml"]]),
    "w:body"
  )
  stopifnot(!is_absent(body))
  styles <- parts[["word/styles.xml"]]
  for (part in related_parts(parts, c("header", "footer", "theme"))) {
    read_part(parts[[part]])
  }
  return(list(
    parts = parts,
    body = body,
    styles = read_part(if (is.null(styles)) no_styles else styles)
  ))
}

# The part `x` of a .docx as XML. A damaged part can give a warning and no error, and the user
# gets a finding on the file in its place.
read_part <- function(x) {
  return(suppressWarnings(xml2::read_xml(x)))
}

# The styles of a .docx without word/styles.xml.
no_styles <- paste0("<w:styles xmlns:w=\"", word_spaces[1], "\"/>")

# Runs the program `name` with the arguments `args`, and stops when it does not end well in
# `seconds` seconds. `log` is the file for what it prints.
#
# R puts folders of the system into LD_LIBRARY_PATH. The LibreOffice of Ubuntu then finds a link
# to one of its libraries there, and not the libraries beside the real file. So the program
# starts with an empty variable, which counts as none. The variable of R stays as it is.
run_program <- function(name, args, seconds, log) {
  # system2() on Windows passes `env` as an argument, and Windows does not use the variable.
  has_path <- .Platform$OS.type == "unix" &&
    nzchar(Sys.getenv("LD_LIBRARY_PATH"))
  # A program that does not end well gives a warning, and its status tells the same.
  status <- suppressWarnings(system2(
    Sys.which(name),
    args,
    stdout = log,
    stderr = error_file(log),
    timeout = seconds,
    env = if (has_path) "LD_LIBRARY_PATH=" else character()
  ))
  if (identical(status, 124L)) {
    stop(name, " did not finish in ", seconds, " seconds", call. = FALSE)
  }
  if (!identical(status, 0L)) {
    stop(
      name,
      " ended with the status ",
      status,
      first_error(log),
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The file for the error output of a program whose other output goes to `log`.
error_file <- function(log) {
  return(paste0(log, ".err"))
}

# ": " and the first line of the error output beside `log`, or "" without one. A line that starts
# with "Warning:" counts only when there is no other, because LibreOffice writes one without
# Java. "~" is in the place of the home folder of a user.
first_error <- function(log) {
  file <- error_file(log)
  lines <- if (file.exists(file)) readLines(file, warn = FALSE)
  lines <- trimws(iconv(lines, "UTF-8", "UTF-8", sub = "?"))
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) {
    return("")
  }
  line <- c(lines[!startsWith(lines, "Warning:")], lines)[1]
  # A home folder can have a space in its name.
  homes <- c(path.expand("~"), Sys.getenv(c("HOME", "USERPROFILE")))
  homes <- c(chartr("\\", "/", homes), chartr("/", "\\", homes))
  homes <- unique(homes[nchar(homes) > 1])
  for (home in homes[order(-nchar(homes))]) {
    line <- gsub(home, "~", line, fixed = TRUE)
  }
  line <- gsub(
    "([A-Za-z]:)?[/\\\\](home|Users)[/\\\\][^/\\\\[:space:]:'\"]+",
    "~",
    line
  )
  return(paste0(": ", substr(line, 1, 200)))
}

# Writes pages.pdf in the folder `folder` from `docx`, a value of read_docx(), and returns its
# path. In the copy, the line numbers are gone and the headers and the footers are white.
# Neither moves a word, and what is left on a page is then its text. LibreOffice gets a profile
# of its own, because it does not start a second time with a profile in use.
write_pdf <- function(docx, folder, seconds) {
  parts <- docx$parts
  document <- read_part(parts[["word/document.xml"]])
  xml2::xml_remove(xml2::xml_find_all(document, "//w:lnNumType"))
  parts[["word/document.xml"]] <- xml_bytes(document)
  for (name in related_parts(parts, c("header", "footer"))) {
    parts[[name]] <- white_text(parts[[name]])
  }
  copy <- file.path(folder, "pages.docx")
  styles_write_docx(parts, copy, file.path(folder, "copy"))
  folder <- normalizePath(folder, winslash = "/")
  profile <- utils::URLencode(sub("^/*", "/", file.path(folder, "profile")))
  log <- file.path(folder, "soffice.txt")
  run_program(
    "soffice",
    c(
      shQuote(paste0("-env:UserInstallation=file://", profile)),
      "--headless --norestore --convert-to pdf --outdir",
      shQuote(folder),
      shQuote(copy)
    ),
    seconds,
    log
  )
  pdf <- file.path(folder, "pages.pdf")
  if (!file.exists(pdf)) {
    stop("soffice gave no PDF", first_error(log), call. = FALSE)
  }
  return(pdf)
}

# The header or the footer with the bytes `x`, with each run in white.
white_text <- function(x) {
  node <- read_part(x)
  for (run in xml2::xml_find_all(node, ".//w:r")) {
    if (is_absent(xml2::xml_find_first(run, "w:rPr"))) {
      xml2::xml_add_child(run, "w:rPr", .where = 0)
    }
    properties <- xml2::xml_find_first(run, "w:rPr")
    xml2::xml_remove(xml2::xml_find_all(properties, "w:color"))
    xml2::xml_add_child(properties, "w:color", "w:val" = "FFFFFF")
  }
  return(xml_bytes(node))
}

# The findings ---------------------------------------------------------------------

# The findings `detail`. `fonts` is a list with the fonts of the document at the place of each
# one, and `depends` tells whether another font can be the cause.
page_findings <- function(detail, fonts, depends = TRUE) {
  detail <- as.character(unlist(detail))
  out <- data.frame(detail = detail, depends = rep(depends, length(detail)))
  out$fonts <- unname(fonts)
  return(out)
}

# The fonts of the units `i` of `units` together.
fonts_at <- function(units, i) {
  return(unique(as.character(unlist(units$fonts[i]))))
}

# The font of most of the text of `units` outside the displays and the headings, and without
# such a text that of most of the text. `fonts` is the value of docx_fonts().
main_font <- function(units, fonts) {
  body <- fonts$id %in% units$id[units$display == 0] & !fonts$heading
  if (any(body)) {
    fonts <- fonts[body, ]
  }
  size <- tapply(fonts$size, fonts$font, sum)
  return(as.character(names(which.max(size))))
}

# What each line on the file says on each table of `units` with a cell that no page shows, a character
# vector. Stops when more than half of the cells of a table, or of the paragraphs outside the
# tables, are not found, because the words of the pages are then not those of the file.
lost_cells <- function(units) {
  out <- character(0)
  most <- character(0)
  for (k in unique(units$table)) {
    own <- units$table == k
    what <- if (k == 0) {
      "paragraphs"
    } else {
      paste("cells of", units$name[own][1])
    }
    # Outside the tables, the characters count. A cell is lost with one of its paragraphs.
    lost <- if (k == 0) {
      is.na(unlist(units$place[own]))
    } else {
      tapply(vapply(units$place[own], anyNA, logical(1)), units$cell[own], any)
    }
    if (mean(lost) > 0.5) {
      most <- c(most, what)
    } else if (k > 0 && any(lost)) {
      what <- sub("^c", "C", what)
      out <- c(out, paste0(what, " that no page shows: ", sum(lost)))
    }
  }
  if (length(most) > 0) {
    most <- paste(
      "no page shows most of the",
      paste(most, collapse = " and the ")
    )
    stop(paste(c(most, out), collapse = ". "), call. = FALSE)
  }
  return(out)
}

# The rows `rows` of the findings on `units` in parts, in their order: one for each paragraph,
# and one for the cells of one column of a table on one page with the same fonts. `unit` is the
# row in `units`. Two paragraphs with the same text are two parts. An empty list without rows.
by_place <- function(rows, units) {
  if (is.null(rows)) {
    return(list())
  }
  i <- rows$unit
  fonts <- vapply(
    i,
    function(k) return(paste(sort(fonts_at(units, k)), collapse = "|")),
    character(1)
  )
  key <- ifelse(
    units$table[i] > 0,
    paste("table", units$table[i], units$at[i], rows$page, fonts),
    paste("paragraph", units$id[i])
  )
  return(split(rows, factor(key, unique(key))))
}

# At most three of the texts `x`, and the number of the others.
some_of <- function(x) {
  shown <- paste(utils::head(x, 3), collapse = ", ")
  more <- length(x) - 3
  return(if (more > 0) paste(shown, "and", more, "more") else shown)
}

# A number in the text of a cell: its sign, its digits with their separators and a percent
# sign. A no-break or a thin space between groups of three digits belongs to it. A digit after
# a letter, as in "S12", starts none.
table_number_pattern <- paste0(
  "(?<![\\p{L}\\p{N}.,])[<>\u2264\u2265]?(?:(?<![\\p{N}])[-+\u2212\u00b1])?",
  "(?:\\p{Nd}{1,3}(?:[\u00a0\u2009\u202f]\\p{Nd}{3}(?!\\p{Nd}))+|\\p{Nd}+)",
  "(?:[.,\u00b7']\\p{Nd}+)*(?:[\u00a0\u2009\u202f]?%)?"
)

# The findings on the numbers of the tables of `units`, a value of place_units(), that stand on
# more than one line of `words`: one for each column.
split_numbers <- function(units, words) {
  cells <- which(units$table > 0)
  rows <- lapply(cells, function(i) {
    text <- units$text[i]
    at <- gregexpr(table_number_pattern, text, perl = TRUE)[[1]]
    if (at[1] < 0) {
      return(NULL)
    }
    # The places of place_units() leave out the white space.
    order <- cumsum(!is_space(strsplit(text, "")[[1]]))
    to <- at + attr(at, "match.length") - 1L
    lines <- vapply(
      seq_along(at),
      function(k) {
        place <- units$place[[i]][unique(order[seq(at[k], to[k])])]
        return(count_lines(words[place[!is.na(place)], ]))
      },
      integer(1)
    )
    split <- which(lines > 1)
    first <- vapply(
      split,
      function(k) {
        place <- units$place[[i]][order[at[k]]]
        return(words$page[place])
      },
      numeric(1)
    )
    return(data.frame(
      where = rep(units$where[i], length(split)),
      unit = rep(i, length(split)),
      page = first,
      detail = paste0(
        squeeze_space(substring(text, at, to)[split]),
        " over ",
        lines[split],
        " lines",
        recycle0 = TRUE
      )
    ))
  })
  rows <- do.call(rbind, rows)
  by_column <- by_place(rows, units)
  return(page_findings(
    lapply(by_column, function(x) {
      return(paste0(
        "page ",
        x$page[1],
        ", ",
        x$where[1],
        ": a number is split over lines: ",
        some_of(x$detail)
      ))
    }),
    lapply(by_column, function(x) return(fonts_at(units, x$unit)))
  ))
}

# The number of lines on which the words `words` stand, in their order.
count_lines <- function(words) {
  return(as.integer(nrow(words) > 0) + sum(next_line(words)))
}

# The findings on the words of `units` outside the margins of their page: one for each column
# of a table and one for each paragraph. `text` is the value of pdf_words().
outside_words <- function(units, text) {
  words <- text$words
  rows <- lapply(seq_len(nrow(units)), function(i) {
    at <- unique(units$place[[i]])
    at <- at[!is.na(at)]
    w <- words[at, ]
    page <- text$pages[w$page, ]
    # The section of the paragraph gives the page. The space above and below the letters
    # belongs to a word, so it MAY cross the margin.
    high <- (w$bottom - w$top) / 2
    side <- units$margins[[i]]
    out <- w$left < side[["left"]] - margin_slack |
      w$right > page$width - side[["right"]] + margin_slack |
      w$top < side[["top"]] - high |
      w$bottom > page$height - side[["bottom"]] + high
    return(data.frame(
      where = rep(units$where[i], sum(out)),
      unit = rep(i, sum(out)),
      page = w$page[out],
      word = w$text[out]
    ))
  })
  rows <- do.call(rbind, rows)
  places <- by_place(rows, units)
  return(page_findings(
    lapply(places, function(x) {
      return(paste0(
        "page ",
        x$page[1],
        ", ",
        x$where[1],
        ": outside the margins of the page: ",
        some_of(encodeString(unique(x$word), quote = "\""))
      ))
    }),
    lapply(places, function(x) return(fonts_at(units, x$unit)))
  ))
}

# The part of a word in points that MAY stand beyond a margin.
margin_slack <- 2

# The images of the `count` pages of `pdf`, in the order of the pages. Stops when one is absent.
page_images <- function(pdf, folder, count, seconds) {
  prefix <- file.path(folder, "page")
  run_program(
    "pdftoppm",
    c("-r 36 -gray", shQuote(pdf), shQuote(prefix)),
    seconds,
    file.path(folder, "pdftoppm.txt")
  )
  images <- list.files(folder, "^page-[0-9]+\\.pgm$", full.names = TRUE)
  number <- as.integer(sub("^.*-([0-9]+)\\.pgm$", "\\1", images))
  if (count == 0 || !setequal(number, seq_len(count))) {
    stop(
      "pdftoppm gave ",
      length(images),
      " pages, and pdftotext ",
      count,
      call. = FALSE
    )
  }
  return(images[order(number)])
}

# The findings on the pages without ink between the upper and the lower margin of the first
# section. `images` holds the image of each page of `pages`, and `font` the font of the text.
blank_pages <- function(images, pages, units, font) {
  side <- if (nrow(units) > 0) units$margins[[1]] else c(top = 72, bottom = 72)
  blank <- vapply(
    seq_along(images),
    function(i) {
      ink <- pgm_rows(images[i]) < 250
      at <- (seq_len(nrow(ink)) - 0.5) / nrow(ink) * pages$height[i]
      inside <- at > side[["top"]] & at < pages$height[i] - side[["bottom"]]
      return(!any(ink[inside, ]))
    },
    logical(1)
  )
  detail <- paste0("page ", which(blank), " is blank", recycle0 = TRUE)
  return(page_findings(detail, rep(list(font), length(detail))))
}

# The grey values of the image `file` of pdftoppm as a matrix with one row for each line.
pgm_rows <- function(file) {
  bytes <- readBin(file, "raw", file.size(file))
  ends <- which(bytes == as.raw(10L))[1:3]
  size <- if (!anyNA(ends)) {
    line <- rawToChar(bytes[seq(ends[1] + 1L, ends[2] - 1L)])
    as.integer(strsplit(line, " ")[[1]])
  }
  if (length(size) != 2 || length(bytes) - ends[3] != prod(size)) {
    stop("pdftoppm gave a page that is not whole", call. = FALSE)
  }
  return(matrix(
    as.integer(bytes[-seq_len(ends[3])]),
    ncol = size[1],
    byrow = TRUE
  ))
}

# The findings on two displays that follow each other and have words on one page. No font is
# the cause, because finish_docx() starts a new page between them.
shared_pages <- function(units, words) {
  pages_of <- function(k) {
    at <- unlist(units$place[units$display == k])
    return(unique(words$page[at[!is.na(at)]]))
  }
  second <- unique(units$display[units$follows])
  detail <- lapply(second, function(k) {
    shared <- intersect(pages_of(k - 1L), pages_of(k))
    if (length(shared) == 0) {
      return(NULL)
    }
    name <- function(k) return(units$name[match(k, units$display)])
    return(paste0(
      "page ",
      shared[1],
      ": ",
      name(k),
      " directly follows ",
      name(k - 1L),
      " on the same page"
    ))
  })
  shown <- !vapply(detail, is.null, logical(1))
  fonts <- lapply(second[shown], function(k) {
    return(fonts_at(units, units$display %in% c(k - 1L, k)))
  })
  return(page_findings(detail, fonts, depends = FALSE))
}
