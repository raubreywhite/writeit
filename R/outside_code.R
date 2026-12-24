# The code that a file of resources/ reads from another folder. The record of render_built()
# covers the files of resources/ only, so a change of such code would not make the draft old.
# The rule draft_current fails it.

# The functions that read code from a file, each with the argument that names the file.
code_readers <- c(
  source = "file",
  sys.source = "file",
  read_chunk = "path",
  knit_child = "input"
)
# The definitions of these functions, for the names of their arguments.
code_reader_functions <- function() {
  return(list(
    source = source,
    sys.source = sys.source,
    read_chunk = knitr::read_chunk,
    # knit_child() gives its arguments to knit().
    knit_child = function(input, output, tangle, text, ...) return(NULL)
  ))
}

# The functions that call a function which they get as an argument.
appliers <- c(
  "lapply",
  "sapply",
  "vapply",
  "Map",
  "mapply",
  "do.call",
  "walk",
  "map"
)

# The options of a chunk that name a file with code.
chunk_file_options <- c("child", "file")

# The rows of draft_current on the files of resources/ of the draft folder `draft`: each file
# .qmd, .Rmd or .R, at any depth, that reads code from outside resources/.
outside_code_rows <- function(path, draft) {
  top <- file.path(path, draft, built_resources)
  if (!dir.exists(top)) {
    return(current_row(character(0), character(0)))
  }
  top <- normalizePath(top, winslash = "/")
  files <- render_sources(dirname(top))
  files <- files[grepl("\\.(qmd|rmd|r)$", files, ignore.case = TRUE)]
  files <- paste0(dirname(top), "/", files, recycle0 = TRUE)
  reads <- stats::setNames(lapply(files, code_reads), files)
  bad <- lapply(files, function(f) return(rep(FALSE, nrow(reads[[f]]))))
  names(bad) <- files
  runs <- code_runs(reads, top)
  for (i in seq_len(nrow(runs))) {
    f <- runs$file[i]
    bad[[f]] <- bad[[f]] | is_outside(reads[[f]]$file, runs$folder[i], top)
  }
  rows <- lapply(files, function(f) {
    x <- reads[[f]][bad[[f]], , drop = FALSE]
    file <- paste0(draft, "/", built_resources, substring(f, nchar(top) + 1L))
    return(current_row(
      rep(file, nrow(x)),
      paste0(
        file,
        ":",
        x$line,
        ": ",
        x$text,
        ifelse(
          is.na(x$file),
          paste(
            " does not name its file as one string, so nothing shows which code",
            "it reads. Write the path of a file of resources/ there"
          ),
          paste(
            " reads code from outside resources/, so nothing shows a change of",
            "it. Move that file into resources/, and write its path from there"
          )
        ),
        recycle0 = TRUE
      )
    ))
  })
  none <- current_row(character(0), character(0))
  return(do.call(rbind, c(list(none), rows)))
}

# The working directories in which each file of `reads` runs, as a data.frame with `file` and
# `folder`. `reads` holds the code_reads() of each file, named by its path, and `top` is the
# folder resources/.
#
# The render runs in resources/, and so does each child document, each include and the code in
# them, whatever their folder is. A script runs where its caller runs, and with chdir = TRUE
# in its own folder. A script that no other file names runs in resources/.
code_runs <- function(reads, top) {
  runs <- data.frame(file = character(0), folder = character(0))
  add <- function(file, folder) {
    now <- data.frame(
      file = file,
      folder = rep(folder, length.out = length(file))
    )
    now <- now[
      !paste(now$file, now$folder) %in% paste(runs$file, runs$folder),
    ]
    return(rbind(runs, unique(now)))
  }
  follow <- function(from) {
    i <- from
    while (i <= nrow(runs)) {
      x <- reads[[runs$file[i]]]
      to <- full_path(x$file, runs$folder[i])
      folder <- ifelse(x$chdir, dirname(to), runs$folder[i])
      known <- to %in% names(reads) & grepl("\\.r$", to, ignore.case = TRUE)
      runs <<- add(to[known], folder[known])
      i <- i + 1L
    }
    return(invisible(NULL))
  }
  is_script <- grepl("\\.r$", names(reads), ignore.case = TRUE)
  runs <- add(names(reads)[!is_script], top)
  follow(1L)
  for (f in setdiff(names(reads), runs$file)) {
    if (!f %in% runs$file) {
      from <- nrow(runs) + 1L
      runs <- add(f, top)
      follow(from)
    }
  }
  return(runs)
}

# The places where the file `file` reads code from a file, as a data.frame: `line`; `text`,
# the code; `file`, the path that it names, or NA when that is not one string; and `chdir`,
# TRUE for a call with chdir = TRUE, which runs the file in its own folder.
code_reads <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  if (grepl("\\.r$", file, ignore.case = TRUE)) {
    return(calls_that_read(lines, 0L))
  }
  chunks <- r_chunks(lines)
  rows <- lapply(chunks, function(at) {
    return(rbind(
      header_reads(lines[at$from], at$from),
      option_reads(lines[at$body], at$from),
      calls_that_read(lines[at$body], at$from)
    ))
  })
  own <- unlist(lapply(chunks, function(at) return(c(at$from, at$body))))
  text <- setdiff(seq_along(lines), own)
  return(do.call(
    rbind,
    c(
      list(no_reads()),
      rows,
      lapply(text, function(i) return(inline_reads(lines[i], i))),
      list(include_reads(lines))
    )
  ))
}

# A value of code_reads(), with a row for each element of `file`.
read_rows <- function(line, text, file, chdir = FALSE) {
  n <- length(file)
  return(data.frame(
    line = rep(line, n),
    text = rep(text, n),
    file = file,
    chdir = rep(chdir, n)
  ))
}

no_reads <- function() {
  return(read_rows(1L, "", character(0)))
}

# The R chunks of the lines `lines`: a list with `from`, the line of the header, and `body`,
# the lines of the code.
r_chunks <- function(lines) {
  open <- grep("^[\\s>]*```+\\s*\\{\\s*[rR]\\b", lines, perl = TRUE)
  close <- grep("^[\\s>]*```+\\s*$", lines, perl = TRUE)
  return(lapply(open, function(i) {
    end <- c(close[close > i], length(lines) + 1L)[1]
    return(list(from = i, body = seq_len(end - i - 1L) + i))
  }))
}

# The code_reads() of the options in the header `header` of a chunk, such as child = "a.qmd".
header_reads <- function(header, line) {
  options <- sub(
    "^[\\s>]*```+\\s*\\{\\s*[rR]\\b[\\s,]*",
    "",
    header,
    perl = TRUE
  )
  options <- sub("\\}\\s*$", "", options)
  # A label such as my-plot is code too. A header that is no code has no such option.
  code <- parse_or_none(paste0("alist(", options, ")"))
  if (length(code) == 0) {
    return(no_reads())
  }
  given <- as.list(code[[1]])[-1]
  given <- given[names(given) %in% chunk_file_options]
  rows <- lapply(names(given), function(n) {
    text <- paste("the chunk option", n)
    return(read_rows(line, text, named_files(given[[n]])))
  })
  return(do.call(rbind, c(list(no_reads()), rows)))
}

# The code_reads() of the option lines "#| child: a.qmd" in the code `body` of a chunk whose
# header is on the line `line`.
option_reads <- function(body, line) {
  is_option <- cumsum(!grepl("^\\s*#\\|", body)) == 0
  text <- sub("^\\s*#\\| ?", "", body[is_option])
  options <- tryCatch(
    yaml::yaml.load(
      paste(text, collapse = "\n"),
      # The text of an expression is no path.
      handlers = list(expr = function(x) return(NA_character_))
    ),
    error = function(e) return(NULL)
  )
  if (!is.list(options)) {
    return(no_reads())
  }
  given <- options[names(options) %in% chunk_file_options]
  rows <- lapply(names(given), function(n) {
    at <- line + grep(paste0("^", n, "\\s*:"), text)[1]
    return(read_rows(
      at,
      paste("the chunk option", n),
      as.character(unlist(given[[n]]))
    ))
  })
  return(do.call(rbind, c(list(no_reads()), rows)))
}

# The code_reads() of the inline code of the line `x`, such as `r source("a.R")`.
inline_reads <- function(x, line) {
  code <- regmatches(x, gregexpr("(?<=`r )[^`]+(?=`)", x, perl = TRUE))[[1]]
  rows <- lapply(code, calls_that_read, before = line - 1L)
  return(do.call(rbind, c(list(no_reads()), rows)))
}

# The code_reads() of each {{< include a.qmd >}}. Three braces show the text of one.
include_reads <- function(lines) {
  pattern <- "(?<!\\{)\\{\\{<\\s*include\\s+(.*?)\\s*>\\}\\}"
  found <- regmatches(lines, gregexpr(pattern, lines, perl = TRUE))
  text <- as.character(unlist(found))
  file <- sub(pattern, "\\1", text, perl = TRUE)
  return(data.frame(
    line = rep(seq_along(lines), lengths(found)),
    text = text,
    file = gsub("^[\"']|[\"']$", "", file),
    chdir = rep(FALSE, length(text))
  ))
}

# The code_reads() of the calls of code_readers in the code `lines`. `before` is the number of
# lines before it. Code that R cannot parse gives none, because it does not run either.
calls_that_read <- function(lines, before) {
  code <- parse_or_none(lines)
  at <- vapply(attr(code, "srcref"), function(r) return(r[1]), integer(1))
  rows <- lapply(seq_along(code), function(i) {
    found <- lapply(calls_in(code[[i]]), reader_files)
    found <- Filter(Negate(is.null), found)
    return(do.call(
      rbind,
      lapply(found, function(f) {
        return(read_rows(before + at[i], f$text, f$files, f$chdir))
      })
    ))
  })
  return(do.call(rbind, c(list(no_reads()), rows)))
}

# The parsed code `lines`, or an empty list when it does not parse.
parse_or_none <- function(lines) {
  return(tryCatch(
    parse(text = lines, keep.source = TRUE),
    error = function(e) return(list())
  ))
}

# Each call in the code `x`, at any depth.
calls_in <- function(x) {
  if (!is.call(x) && !is.pairlist(x) && !is.expression(x)) {
    return(list())
  }
  parts <- as.list(x)
  # An empty argument, as in x[, 1], cannot be passed to a function.
  parts <- parts[!vapply(parts, identical, logical(1), quote(expr = ))]
  inside <- unlist(unname(lapply(parts, calls_in)), recursive = FALSE)
  return(c(if (is.call(x)) list(x), inside))
}

# What the call `x` reads: a list of `text`, its name; `files`, a value of named_files(); and
# `chdir` of code_reads().
# NULL when it reads no code from a file.
reader_files <- function(x) {
  name <- called_name(x[[1]])
  if (name %in% names(code_readers)) {
    fn <- code_reader_functions()[[name]]
    args <- tryCatch(
      as.list(match.call(fn, x, expand.dots = FALSE)),
      error = function(e) return(list())
    )
    file <- args[[code_readers[[name]]]]
    if (is.null(file)) {
      return(NULL)
    }
    return(list(
      text = paste0(name, "()"),
      files = named_files(file),
      chdir = isTRUE(args[["chdir"]]) ||
        identical(args[["chdir"]], as.name("T"))
    ))
  }
  if (name %in% appliers) {
    given <- vapply(as.list(x)[-1], called_name, character(1))
    given <- intersect(given, names(code_readers))
    if (length(given) > 0) {
      text <- paste0(name, "() with ", given[1], "()")
      return(list(text = text, files = NA_character_, chdir = FALSE))
    }
  }
  return(NULL)
}

# The name of the function that the code `x` names, such as "source" for source, "source" and
# base::source, or "".
called_name <- function(x) {
  if (is.call(x) && length(x) == 3 && called_name(x[[1]]) %in% c("::", ":::")) {
    x <- x[[3]]
  }
  if (is.symbol(x) || is_one_string(x)) {
    return(as.character(x))
  }
  return("")
}

# The files that the code `x` names: the strings of one string or of c() of strings, none for
# NULL, and NA for other code.
named_files <- function(x) {
  if (is.null(x)) {
    return(character(0))
  }
  value <- if (is_constant(x)) eval(x, baseenv())
  return(if (is.character(value)) value else NA_character_)
}

# TRUE for each path of `file` that is outside the folder `top`, for code that runs in the
# folder `folder`. NA is outside.
is_outside <- function(file, folder, top) {
  full <- full_path(file, folder)
  return(is.na(full) | !startsWith(full, paste0(top, "/")))
}

# The full path of each path of `file` for code that runs in the folder `folder`. NA and an
# address such as https://example.org/a.R give NA.
full_path <- function(file, folder) {
  absolute <- grepl("^(/|~|\\\\|[A-Za-z]:)", file)
  full <- ifelse(
    absolute,
    path.expand(file),
    paste0(folder, "/", file, recycle0 = TRUE)
  )
  full <- vapply(full, plain_path, character(1), USE.NAMES = FALSE)
  full[is.na(file) | grepl("^[A-Za-z][A-Za-z+.-]+:", file)] <- NA
  return(full)
}

# The path `x` without the parts "." and "..".
plain_path <- function(x) {
  out <- character(0)
  for (part in strsplit(x, "[/\\\\]+")[[1]]) {
    if (part == "..") {
      out <- out[-length(out)]
    } else if (part != ".") {
      out <- c(out, part)
    }
  }
  return(paste(out, collapse = "/"))
}
