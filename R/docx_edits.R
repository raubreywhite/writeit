#' Make tracked edits and replies in a coauthor's Word file
#'
#' `track_edits()` writes a copy of a `.docx` file with the edits of a YAML file as tracked
#' changes, and with its replies to comments. The file of the coauthor does not change, and
#' its earlier tracked changes and comments stay.
#'
#' @param docx The path of the coauthor's `.docx` file.
#' @param edits The path of the YAML file with the edits and the replies.
#' @param out The path of the `.docx` file to write. It MUST NOT exist. Its folder is created.
#' @param author The name on each new change and reply, as one string.
#' @param date Their date: a `Date`, a `POSIXct`, or a string such as `"2027-01-15"` or
#'   `"2027-01-15T09:30:00Z"`.
#' @section The file of edits:
#' The file is a list, and each item has two keys:
#' - An edit has `find` and `replace`. `find` is text that is in the document once, in one
#'   paragraph. An empty `replace` deletes it. To insert text, repeat `find` in `replace`
#'   with the new text.
#' - A reply has `comment` and `reply`. `comment` is the text of a comment, or its start,
#'   that is there once. Each line of `reply` is a paragraph, also an empty one.
#'   Empty lines at its end are left out.
#'
#' ```yaml
#' - find: a cohort of 100 adults
#'   replace: a cohort of 120 adults
#' - find: "very "
#'   replace: ""
#' - comment: Is this the final number
#'   reply: Yes, it is.
#' ```
#'
#' Each value is text, also a number such as `5.10`. Put a value in quotes when it holds `: `
#' or ` #`, or when a space at its start or end counts. `find` MUST have the signs of the Word
#' file, such as a non-breaking space or a curly quote. The body, the headers, the footers,
#' the footnotes and the endnotes count as the document. Hidden text does not.
#' @details
#' A tracked change is as small as whole words allow: the words that `find` and `replace`
#' share at the start and at the end stay untouched. A change of the format ends a word too.
#'
#' The format of the new text follows these rules:
#' - A character that stays the same at the start or at the end of a changed word keeps its
#'   format.
#' - The other new text takes the format of the text that it replaces. When that text has more
#'   than one format, such as plain and superscript, the function stops. Give an item for each
#'   format.
#' - Text that replaces nothing takes the format of the text before it. After superscript or
#'   subscript, a space or a sign of punctuation takes the nearest other format. A letter or a
#'   number directly before or after such text stops, because its format is not clear.
#'   Superscript or subscript from a character style counts too.
#'
#' The place of an edit decides its form:
#' - In an earlier insertion of `author`, the inserted text itself changes. This change is not
#'   tracked: a person who rejects the insertion rejects it too.
#' - In an insertion of another person, the edit is a tracked change inside it.
#' - At the border of an earlier insertion of `author`, new text is a tracked change of its own.
#'   A replacement that goes over the border stops. Give an item for each side.
#' - Two earlier insertions of `author` side by side stay two, and they have a border between
#'   them. New words at that border are a tracked change of their own. A changed word belongs to
#'   the insertion that it stands in, also at the border: `result` to `results`.
#' - In text that a person deleted, the function stops.
#'
#' The function stops, names each item at fault, and writes nothing in these cases:
#' - A `find` or a `comment` is not there, or it is there more than once.
#' - The change goes over a field such as a citation, a hyperlink, a footnote mark or a content
#'   control. The same holds for moved text, hidden text, a picture, an equation and a symbol.
#'   Each of them MAY stand in the part of `find` that stays the same.
#' - The text is in a text box.
#' - Word can show or hide a part of the text, and the function does not know which: more than one
#'   of the run, its styles and the styles below them sets hidden text. It stops when `find` goes
#'   over such text, when `find` could be there a second time, and when the change stands
#'   directly beside such text.
#' - Two items share text, or make changes at the same place.
#' - The change fits two places that differ in the format or in the tracked changes. An example
#'   is one of two equal words, where only one is bold.
#'
#' A reply goes into the thread of its comment. Word has threads of one level, so a reply to
#' a reply goes to the end of the same thread.
#'
#' When two tracked changes of the coauthor's file have the same id, the second one gets a new
#' id in `out`. Word gives new ids too, each time it saves a file.
#'
#' The function runs [check_tracked_edits()] before it writes `out`.
#' @return `out`, invisibly.
#' @examplesIf requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()
#' folder <- tempfile("track_edits")
#' dir.create(folder)
#' coauthor <- file.path(folder, "coauthor.docx")
#' text <- file.path(folder, "text.md")
#' writeLines("We followed a cohort of 100 adults.", text)
#' rmarkdown::pandoc_convert(text, to = "docx", output = coauthor)
#'
#' edits <- file.path(folder, "edits.yml")
#' writeLines(c("- find: 100 adults", "  replace: 120 adults"), edits)
#' out <- file.path(folder, "edited.docx")
#' track_edits(coauthor, edits, out, author = "A. Author", date = "2027-01-15")
#' check_tracked_edits(coauthor, edits, out, author = "A. Author", date = "2027-01-15")
#' unlink(folder, recursive = TRUE)
#' @seealso The article "Working with coauthors" on the website of writeit, for the place of
#'   this step in the work with a coauthor.
#' @family coauthor files
#' @export
track_edits <- function(docx, edits, out, author, date) {
  check_docx_path(docx, "docx")
  if (!is_nonempty_string(out)) {
    stop("`out` must be the path of one file.", call. = FALSE)
  }
  same <- normalizePath(out, mustWork = FALSE) == normalizePath(docx)
  if (same || file.exists(out)) {
    stop(
      "`out` must be the path of a new file. ",
      if (same) "It is `docx`, the file of the coauthor." else "It exists.",
      call. = FALSE
    )
  }
  who <- edit_author(author, date)
  items <- read_edits(edits)
  x <- open_docx(docx)
  plan <- plan_edits(x, items, who$author)
  stop_on_items(plan$problems, basename(docx), basename(edits))
  folder <- tempfile("track_edits")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  made <- file.path(folder, "made.docx")
  parts <- write_edits(x, plan, who)
  styles_write_docx(parts, made, file.path(folder, "parts"))
  faults <- edit_faults(docx, items, made, who)
  if (length(faults) > 0) {
    stop(
      "track_edits() wrote nothing, because the result failed its check:\n",
      paste0("- ", faults, collapse = "\n"),
      call. = FALSE
    )
  }
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(made, out, overwrite = FALSE)) {
    stop("track_edits() could not write ", out, ".", call. = FALSE)
  }
  return(invisible(out))
}

# Stops unless `x`, the value of the argument `name`, is the path of a file.
check_docx_path <- function(x, name) {
  if (!is_nonempty_string(x) || !file.exists(x) || dir.exists(x)) {
    stop("`", name, "` must be the path of one existing file.", call. = FALSE)
  }
  return(invisible(NULL))
}

# The author and the date of the changes, as Word writes them.
edit_author <- function(author, date) {
  if (!is_nonempty_string(author) || !nzchar(trimws(author))) {
    stop("`author` must be one name.", call. = FALSE)
  }
  if (inherits(date, c("Date", "POSIXct")) && length(date) == 1) {
    date <- format(date, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }
  if (is_nonempty_string(date) && grepl("^\\d{4}-\\d{2}-\\d{2}$", date)) {
    date <- paste0(date, "T00:00:00Z")
  }
  form <- "%Y-%m-%dT%H:%M:%SZ"
  time <- if (is_nonempty_string(date)) {
    as.POSIXct(strptime(date, form, tz = "UTC"))
  }
  if (is.null(time) || !identical(format(time, form), date)) {
    stop(
      "`date` must be a date, such as \"2027-01-15\" or \"2027-01-15T09:30:00Z\".",
      call. = FALSE
    )
  }
  return(list(author = author, date = date))
}

# The items of the edits file `file`: a list of lists with `find` and `replace`, or with
# `comment` and `reply`. Each scalar of YAML stays the text that the file has.
read_edits <- function(file) {
  check_docx_path(file, "edits")
  scalars <- c(
    "null",
    "int",
    "int#hex",
    "int#oct",
    "int#base60",
    "int#na",
    "float",
    "float#fix",
    "float#exp",
    "float#inf",
    "float#neginf",
    "float#nan",
    "float#na",
    "float#base60",
    "bool#yes",
    "bool#no",
    "bool#na",
    "str#na"
  )
  as_text <- rep(list(function(x) return(x)), length(scalars) + 1)
  names(as_text) <- c("seq", scalars)
  text <- readLines(file, warn = FALSE, encoding = "UTF-8")
  items <- tryCatch(
    yaml::yaml.load(
      paste(text, collapse = "\n"),
      eval.expr = FALSE,
      handlers = as_text
    ),
    error = function(e) {
      stop(
        basename(file),
        " is not valid YAML: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  if (!is.list(items) || !is.null(names(items)) || length(items) == 0) {
    stop(
      basename(file),
      " must be a list of items, and each one starts with \"- find:\" or \"- comment:\".",
      call. = FALSE
    )
  }
  problems <- vapply(items, item_problem, character(1))
  names(problems) <- paste("Item", seq_along(items))
  stop_on_items(problems[nzchar(problems)], basename(file), basename(file))
  return(items)
}

# What is wrong with the form of one item of the edits file, or "".
item_problem <- function(item) {
  keys <- if (is.list(item)) sort(names(item))
  forms <- list(c("find", "replace"), c("comment", "reply"))
  if (!list(keys) %in% forms) {
    return(
      "it must have the keys find and replace, or the keys comment and reply."
    )
  }
  for (key in keys) {
    problem <- value_problem(item[[key]], key)
    if (nzchar(problem)) {
      return(paste0("`", key, "` ", problem))
    }
  }
  if (identical(item[[1]], item[[2]]) && "find" %in% keys) {
    return("`find` and `replace` are the same.")
  }
  return("")
}

# What is wrong with `value`, that of the key `key`, or "".
value_problem <- function(value, key) {
  if (!is_one_string(value)) {
    return("must be one text.")
  }
  if (key != "replace" && !nzchar(trimws(value))) {
    return("is empty.")
  }
  if (key %in% c("find", "replace") && grepl("[\r\n]", value)) {
    return(
      "holds a line break. An edit stays in one paragraph. For a long text, use >- of YAML."
    )
  }
  if (grepl("[\\x01-\\x08\\x0b\\x0c\\x0e-\\x1f]", value, perl = TRUE)) {
    return("holds a control character, which Word does not read.")
  }
  return("")
}

# Stops with the problems `problems`, named by item, when there is one.
stop_on_items <- function(problems, docx, edits) {
  if (length(problems) == 0) {
    return(invisible(NULL))
  }
  stop(
    edits,
    if (docx != edits) paste0(" does not fit ", docx),
    if (docx == edits) " is not a file of edits",
    ". Nothing was written.\n",
    paste0("- ", names(problems), ": ", problems, collapse = "\n"),
    call. = FALSE
  )
}

# The name of the item number `i` in a message, with its text.
item_name <- function(i, item) {
  key <- names(item)[names(item) %in% c("find", "comment")]
  text <- item[[key]]
  if (nchar(text) > 60) {
    text <- paste0(substr(text, 1, 57), "...")
  }
  return(paste0("Item ", i, " (", key, " \"", text, "\")"))
}

# The place of each item of `items` in `x`, a value of open_docx(): a list with
# - `paragraphs`, the value of read_paragraphs().
# - `changes`, a list with a value of plan_change() for each edit, with `item`, its number,
#   `paragraph`, that of its paragraph, `at`, `find` and `replace`.
# - `replies`, a list with `id`, that of the comment, and `reply` for each reply.
# - `problems`, the message of each item at fault, named by item.
plan_edits <- function(x, items, author) {
  paragraphs <- read_paragraphs(x$docs[x$stories], x$looks)
  comments <- comment_table(x)
  labels <- vapply(
    seq_along(items),
    function(i) return(item_name(i, items[[i]])),
    character(1)
  )
  is_edit <- vapply(items, function(i) return(!is.null(i$find)), logical(1))
  planned <- lapply(items, function(item) {
    if (is.null(item$find)) {
      return(plan_reply(x, item, comments))
    }
    got <- find_once(item$find, paragraphs)
    if (!is.null(got$problem)) {
      return(got)
    }
    p <- paragraphs[[got$paragraph]]
    change <- plan_change(p, got$at, item$find, item$replace, author)
    return(c(change, got, item))
  })
  problem <- lapply(planned, function(one) return(one$problem))
  bad <- lengths(problem) > 0
  problems <- stats::setNames(as.character(unlist(problem[bad])), labels[bad])
  for (i in which(!bad)) {
    planned[[i]]$item <- i
  }
  changes <- planned[is_edit & !bad]
  return(list(
    paragraphs = paragraphs,
    changes = changes,
    replies = planned[!is_edit & !bad],
    problems = c(problems, shared_places(changes, labels))
  ))
}

# The reply `item`, or its problem.
plan_reply <- function(x, item, comments) {
  got <- find_comment(item$comment, comments)
  if (!is.null(got$problem)) {
    return(got)
  }
  id <- comments$id[got$row]
  path <- paste0("//w:commentReference[@w:id='", id, "']")
  placed <- vapply(
    x$docs[x$stories],
    function(doc) return(length(xml2::xml_find_all(doc, path))),
    integer(1)
  )
  if (sum(placed) != 1) {
    return(list(
      problem = "the comment has no place in the text of the document."
    ))
  }
  return(list(id = id, reply = item$reply))
}

# The problem of each change of `changes` that shares text with an earlier one, or that makes
# its change at the same place.
shared_places <- function(changes, labels) {
  out <- character(0)
  for (j in seq_along(changes)) {
    for (i in seq_len(j - 1)) {
      a <- changes[[i]]
      b <- changes[[j]]
      if (a$paragraph == b$paragraph && is_shared(a, b)) {
        out[labels[b$item]] <- paste0(
          "it shares text or the place of its change with item ",
          a$item,
          ". Put the two into one item."
        )
      }
    }
  }
  return(out)
}

is_shared <- function(a, b) {
  meet <- function(from, to) return(from[1] <= to[2] && from[2] <= to[1])
  finds <- meet(
    c(a$at, b$at),
    c(a$at + nchar(a$find), b$at + nchar(b$find)) - 1
  )
  # An insertion has no character of its own, so it also meets a change that it touches.
  wide <- as.integer(a$from > a$to || b$from > b$to)
  return(finds || meet(c(a$from, b$from), c(a$to, b$to) + wide))
}

# The bytes of each part of `x` with the changes and the replies of `plan`.
write_edits <- function(x, plan, who) {
  ids <- new_ids(x)
  in_paragraph <- vapply(plan$changes, function(c) return(c$paragraph), 1L)
  for (i in unique(in_paragraph)) {
    p <- plan$paragraphs[[i]]
    edit_paragraph(p, plan$changes[in_paragraph == i], who, ids)
  }
  touched <- vapply(
    plan$paragraphs[unique(in_paragraph)],
    function(p) return(p$part),
    character(1)
  )
  if (length(plan$replies) > 0) {
    x <- add_replies(x, plan$replies, who, ids)
    touched <- c(touched, names(x$docs))
  }
  for (part in unique(c(touched, x$renewed))) {
    x$parts[[part]] <- clean_bytes(x$docs[[part]])
  }
  return(x$parts)
}
