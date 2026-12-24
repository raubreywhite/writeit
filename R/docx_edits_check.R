# The check of a .docx of track_edits() against the coauthor's file and the file of edits. It
# reads the finished file, and not what track_edits() knows about it.

#' Check the tracked edits of a Word file against its file of edits
#'
#' `check_tracked_edits()` compares the file that [track_edits()] wrote with the coauthor's
#' file and with the file of edits. It stops when `out` holds another change than those of
#' `edits`, or lacks one.
#'
#' @param out The path of the `.docx` file of [track_edits()]. Word gives new ids when it
#'   saves a file, so check the file before you save it in Word.
#' @inheritParams track_edits
#' @details
#' The check makes the file again from `docx`, `edits`, `author` and `date`. Each part of `out`
#' MUST be the same as in that file. Only the order of the attributes, the place of the
#' declarations of prefixes and the compression can differ.
#'
#' Beside that, it asks these questions, which do not need the code that writes the edits:
#' - Is the file without the new changes and replies that of `docx`, in its XML?
#' - Is the text with the new changes that of `docx` with only the edits?
#' - Is each id of a tracked change and of a comment there once in the whole file?
#'
#' Word can split a run of text into two runs with the same format. The comparison with `docx`
#' joins such runs again. An edit in an earlier insertion of `author` is not tracked, so that
#' comparison leaves out the insertions of `author` in the same paragraph.
#' @return `out`, invisibly. On a fault, it stops with a line for each one.
#' @examples
#' \dontrun{
#' check_tracked_edits(
#'   "manuscript/manual/v001_m01_AB.docx",
#'   "manuscript/manual/v001_m01_edits.yml",
#'   "manuscript/manual/v001_m01_AB2.docx",
#'   author = "A. Author",
#'   date = "2027-01-15"
#' )
#' }
#' @family coauthor files
#' @export
check_tracked_edits <- function(docx, edits, out, author, date) {
  check_docx_path(docx, "docx")
  check_docx_path(out, "out")
  who <- edit_author(author, date)
  faults <- edit_faults(docx, read_edits(edits), out, who)
  if (length(faults) > 0) {
    stop(
      basename(out),
      " does not hold exactly the edits of ",
      basename(edits),
      ":\n",
      paste0("- ", faults, collapse = "\n"),
      call. = FALSE
    )
  }
  return(invisible(out))
}

# Each fault of the file `out`, as a string: it MUST be the file `docx` with the items `items`
# as changes of `who`.
edit_faults <- function(docx, items, out, who) {
  x <- open_docx(docx)
  known <- docx_ids(x)
  is_new <- function(id) return(!id %in% known)
  plan <- plan_edits(x, items, who$author)
  if (length(plan$problems) > 0) {
    return(paste0(names(plan$problems), ": ", plan$problems))
  }
  wanted <- write_edits(x, plan, who)
  # write_edits() changed the XML of `x`.
  before <- open_docx(docx)
  after <- open_docx(out)
  faults <- c(id_faults(before, after), package_faults(wanted, after$parts))
  if (!identical(before$stories, after$stories)) {
    return(faults)
  }
  faults <- c(faults, text_faults(plan, after))
  for (id in setdiff(comment_ids(after), known)) {
    drop_comment(after, id)
  }
  drop_own(before, plan, who$author)
  drop_own(after, plan, who$author)
  for (part in before$stories) {
    reject_new(after$docs[[part]], who, is_new)
    faults <- c(
      faults,
      xml_fault(before$docs[[part]], after$docs[[part]], part, is_new)
    )
  }
  return(c(faults, comment_faults(before, after)))
}

# The faults of the ids of `after`, a value of open_docx(). A durable id that is there twice in
# the coauthor's file `before` is not a fault of the edits.
id_faults <- function(before, after) {
  twice <- function(x) {
    ids <- xml2::xml_attr(part_entries(x, "commentsIds"), "durableId")
    return(sum(duplicated(toupper(ids))))
  }
  return(c(
    if (after$repeated) {
      "an id of a tracked change or of a comment is there more than once."
    },
    if (twice(after) > twice(before)) {
      "a durable id of a comment is there more than once."
    }
  ))
}

# The whole package --------------------------------------------------------------

# The faults of the parts `found` against the parts `wanted`, both with the bytes of each one.
package_faults <- function(wanted, found) {
  if (!identical(sort(names(wanted)), sort(names(found)))) {
    other <- c(
      setdiff(names(wanted), names(found)),
      setdiff(names(found), names(wanted))
    )
    return(paste0(
      "the file does not have the parts that the edits give: ",
      paste(other, collapse = ", "),
      "."
    ))
  }
  same <- vapply(
    names(wanted),
    function(part) return(is_same_part(wanted[[part]], found[[part]], part)),
    NA
  )
  return(paste0(
    "the part ",
    names(wanted)[!same],
    " is not the one that the edits give.",
    recycle0 = TRUE
  ))
}

is_same_part <- function(a, b, part) {
  if (identical(a, b)) {
    return(TRUE)
  }
  if (!grepl("[.](xml|rels)$", part, ignore.case = TRUE)) {
    return(FALSE)
  }
  return(identical(normal_xml(a), normal_xml(b)))
}

# The XML in the bytes `x` in a normal form, or the error that it gives: `text`, with the
# attributes of each tag in the order of their names and without the declarations of prefixes,
# and `spaces`, these declarations.
normal_xml <- function(x) {
  doc <- tryCatch(
    xml2::read_xml(x, options = c("NOBLANKS", "NSCLEAN")),
    error = function(e) return(NULL)
  )
  if (is.null(doc)) {
    return(x)
  }
  text <- styles_text(xml_bytes(doc))
  Encoding(text) <- "UTF-8"
  at <- gregexpr("<[^!?/][^>]*>", text, perl = TRUE)
  tags <- regmatches(text, at)[[1]]
  one <- unique(tags)
  marks <- regmatches(
    one,
    gregexpr("[^\\s=<>\"]+=\"[^\"]*\"", one, perl = TRUE)
  )
  is_space <- lapply(marks, grepl, pattern = "^xmlns[:=]")
  spaces <- unlist(Map(function(m, is) return(m[is]), marks, is_space))
  ordered <- Map(
    function(m, is) {
      return(paste(sort(m[!is], method = "radix"), collapse = " "))
    },
    marks,
    is_space
  )
  short <- paste(
    sub("^(<[^\\s/>]+).*$", "\\1", one, perl = TRUE),
    unlist(ordered),
    ifelse(endsWith(one, "/>"), "/>", ">")
  )
  spaces <- sort(unique(spaces), method = "radix")
  # A prefix with two meanings has a place that counts, so the text stays as it is.
  if (!anyDuplicated(sub("=.*$", "", spaces))) {
    regmatches(text, at) <- list(short[match(tags, one)])
  }
  return(list(text = text, spaces = spaces))
}

# Text ---------------------------------------------------------------------------

# The faults of the text of `after` when a person accepts the new changes.
text_faults <- function(plan, after) {
  paragraphs <- read_paragraphs(after$docs[after$stories], after$looks)
  if (length(paragraphs) != length(plan$paragraphs)) {
    return("the file has another number of paragraphs.")
  }
  where <- vapply(plan$changes, function(c) return(c$paragraph), 1L)
  old <- vapply(plan$paragraphs, function(p) return(p$text), character(1))
  new <- vapply(paragraphs, function(p) return(p$text), character(1))
  wanted <- old
  for (i in unique(where)) {
    wanted[i] <- accepted_text(old[i], plan$changes[where == i])
  }
  return(paste0(
    "the new text of ",
    paragraph_name(old[new != wanted]),
    " is not that of the edits.",
    recycle0 = TRUE
  ))
}

# A paragraph with the text `text` in a message.
paragraph_name <- function(text) {
  return(paste0("the paragraph \"", substr(text, 1, 40), "\"", recycle0 = TRUE))
}

# The text `text` of a paragraph with each `find` of `changes` replaced.
accepted_text <- function(text, changes) {
  at <- vapply(changes, function(change) return(change$at), numeric(1))
  for (change in changes[order(at, decreasing = TRUE)]) {
    text <- paste0(
      substr(text, 1, change$at - 1),
      change$replace,
      substring(text, change$at + nchar(change$find))
    )
  }
  return(text)
}

# TRUE for each insertion or deletion of text of `nodes` that is new and of `who`.
is_ours <- function(nodes, who, is_new) {
  above <- xml2::xml_name(xml2::xml_find_first(nodes, "parent::*"))
  return(
    is_new(xml2::xml_attr(nodes, "id")) &
      xml2::xml_attr(nodes, "author") %in% who$author &
      xml2::xml_attr(nodes, "date") %in% who$date &
      !above %in% c("rPr", "trPr")
  )
}

# XML ----------------------------------------------------------------------------

# Rejects each new insertion and deletion of `who` in the document `doc`.
reject_new <- function(doc, who, is_new) {
  pick <- function(path) {
    nodes <- xml2::xml_find_all(doc, path)
    return(nodes[is_ours(nodes, who, is_new)])
  }
  xml2::xml_remove(pick("//w:ins"))
  for (node in pick("//w:del")) {
    xml2::xml_set_name(xml2::xml_find_all(node, "w:r/w:delText"), "t")
    unwrap(node)
  }
  return(invisible(NULL))
}

# Removes the insertions of `author` from the paragraphs of `x` where a change of `plan` stands
# in one of them. Such a change is not tracked, so it cannot be rejected alone.
drop_own <- function(x, plan, author) {
  for (change in plan$changes) {
    if (change$own) {
      p <- plan$paragraphs[[change$paragraph]]
      node <- xml2::xml_find_all(x$docs[[p$part]], paragraph_path)[[p$place]]
      found <- xml2::xml_find_all(node, ".//w:ins[not(parent::w:rPr)]")
      xml2::xml_remove(found[xml2::xml_attr(found, "author") %in% author])
    }
  }
  return(invisible(NULL))
}

# The fault of the XML `new` of the part `part` against `old`, or NULL.
xml_fault <- function(old, new, part, is_new) {
  paragraphs <- lapply(list(old, new), xml2::xml_find_all, "//w:p")
  text <- lapply(paragraphs, node_strings)
  if (length(text[[1]]) == length(text[[2]])) {
    for (i in which(text[[1]] != text[[2]])) {
      tidy_paragraph(paragraphs[[1]][[i]], is_new)
      tidy_paragraph(paragraphs[[2]][[i]], is_new)
    }
  }
  if (
    identical(
      node_strings(xml2::xml_root(old)),
      node_strings(xml2::xml_root(new))
    )
  ) {
    return(NULL)
  }
  return(paste0(
    "without the new changes, ",
    part,
    " is not that of the coauthor's file."
  ))
}

# Each of `nodes` as a string, without the declarations of prefixes.
node_strings <- function(nodes) {
  x <- as.character(nodes, options = "as_xml")
  return(gsub(" xmlns(:[^= ]+)?=\"[^\"]*\"", "", x))
}

# Joins the neighbours in the paragraph `node` that a split makes: two insertions of the same
# author and date, two runs with the same format, and two text elements of a run.
# The second half of a split run has a new id on the tracked change of its format.
tidy_paragraph <- function(node, is_new) {
  formats <- xml2::xml_find_all(node, ".//w:rPrChange")
  split <- is_new(xml2::xml_attr(formats, "id"))
  xml2::xml_set_attr(formats[split], "w:id", "new")
  same_change <- function(a, b) {
    marks <- c("author", "date")
    return(identical(xml2::xml_attrs(a)[marks], xml2::xml_attrs(b)[marks]))
  }
  same_run <- function(a, b) {
    form <- function(run) {
      format <- node_strings(xml2::xml_find_all(run, "w:rPr"))
      marks <- xml2::xml_attrs(run)
      # A copied node declares its prefixes again.
      marks <- marks[!startsWith(names(marks), "xmlns")]
      return(list(marks, gsub(" w:id=\"[^\"]*\"", "", format)))
    }
    return(identical(form(a), form(b)))
  }
  join_neighbours(node, "ins", same_change)
  join_neighbours(node, "r", same_run)
  texts <- xml2::xml_find_all(node, ".//w:r/w:t")
  values <- sign_text(texts, xml2::xml_name(texts))
  for (i in rev(seq_along(texts))) {
    text <- texts[[i]]
    after <- xml2::xml_find_first(text, "following-sibling::*[1][self::w:t]")
    if (!is_absent(after)) {
      values[i] <- paste0(values[i], values[i + 1])
      xml2::xml_remove(after)
    }
    xml2::xml_set_text(text, values[i])
    xml2::xml_set_attr(text, "xml:space", "preserve")
  }
  return(invisible(NULL))
}

# Moves the children of each element `tag` in `node` into the same element directly before it
# when same(before, it) is TRUE. The format of a run is there already.
join_neighbours <- function(node, tag, same) {
  path <- paste0("preceding-sibling::*[1][self::w:", tag, "]")
  found <- xml2::xml_find_all(node, paste0(".//w:", tag, "[", path, "]"))
  for (one in rev(found)) {
    before <- xml2::xml_find_first(one, path)
    if (same(before, one)) {
      for (child in xml2::xml_find_all(one, "*[not(self::w:rPr)]")) {
        xml2::xml_add_child(before, child)
      }
      xml2::xml_remove(one)
    }
  }
  return(invisible(NULL))
}

# Comments -------------------------------------------------------------

comment_ids <- function(x) {
  return(xml2::xml_attr(comment_nodes(x), "id"))
}

# Removes the comment `id` and its marks from the XML of `x`.
drop_comment <- function(x, id) {
  same <- paste0("[@w:id='", id, "']")
  xml2::xml_remove(xml2::xml_find_all(
    x$docs[[x$comments]],
    paste0("/*/w:comment", same)
  ))
  for (doc in x$docs[x$stories]) {
    xml2::xml_remove(xml2::xml_find_all(
      doc,
      paste0(
        c(
          "//w:r[w:commentReference",
          "//w:commentRangeStart",
          "//w:commentRangeEnd"
        ),
        same,
        c("]", "", ""),
        collapse = "|"
      )
    ))
  }
  return(invisible(NULL))
}

# The fault of the comments of the coauthor in `after`, or NULL. A comment with a reply MAY
# get the id that names it in the thread.
comment_faults <- function(before, after) {
  old <- comment_nodes(before)
  new <- comment_nodes(after)
  if (length(old) == length(new)) {
    lacks <- "w:p[last()][not(@*[local-name()='paraId'])]"
    bare <- !is.na(xml2::xml_name(xml2::xml_find_first(old, lacks)))
    last <- xml2::xml_find_first(new[bare], "w:p[last()]")
    for (node in last) {
      xml2::xml_set_attr(node, "w14:paraId", NULL, ns = c(w14 = word14))
    }
  }
  if (identical(node_strings(old), node_strings(new))) {
    return(NULL)
  }
  return("a comment of the coauthor's file changed.")
}
