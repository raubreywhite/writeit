# The tracked changes that track_edits() writes into the XML of a coauthor's .docx.

# Makes the changes `changes`, values of plan_change() for the paragraph `p`, in the XML of
# `p`. `who` has the `author` and the `date` of the changes, and `ids` gives the new ids.
edit_paragraph <- function(p, changes, who, ids) {
  p <- split_leaves(p, changes)
  starts <- unlist(lapply(changes, run_starts, p = p))
  p <- split_runs(p, starts, ids)
  changes <- lapply(changes, function(change) {
    change$format <- formats_of(p, change$model)
    return(change)
  })
  # From the last change to the first. The split of an insertion moves only what stands after
  # it, so each earlier run stays where it was.
  from <- vapply(changes, function(change) return(change$from), numeric(1))
  for (change in changes[order(from, decreasing = TRUE)]) {
    make_change(p, change, who, ids)
  }
  return(invisible(NULL))
}

# Splitting ----------------------------------------------------------------------

# `p` with each text element of its runs split where a change of `changes` starts or ends.
split_leaves <- function(p, changes) {
  cuts <- unlist(lapply(changes, function(change) {
    beside <- if (change$side == "before") change$char - 1L else change$char
    return(c(change$from - 1L, change$to, beside))
  }))
  cuts <- sort(unique(cuts[!is.na(cuts) & cuts > 0]))
  for (leaf in unique(p$chars[cuts])) {
    chars <- which(p$chars == leaf)
    ends <- unique(c(cuts[cuts %in% chars], max(chars))) - chars[1] + 1L
    if (length(ends) == 1) {
      next
    }
    node <- p$nodes[[leaf]]
    pieces <- substring(
      p$leaves$text[leaf],
      c(1L, utils::head(ends, -1) + 1L),
      ends
    )
    xml2::xml_set_attr(node, "xml:space", "preserve")
    for (piece in rev(pieces[-1])) {
      xml2::xml_add_sibling(node, node)
      xml2::xml_set_text(next_element(node), piece)
    }
    xml2::xml_set_text(node, pieces[1])
  }
  return(reread(p))
}

reread <- function(p) {
  part <- p$part
  p <- read_paragraph(p$node, p$start, p$ns, p$looks)
  p$part <- part
  return(with_run_numbers(p))
}

next_element <- function(node) {
  return(xml2::xml_find_first(node, "following-sibling::*[1]"))
}

# The leaves of `p` that MUST be the first one of a run for `change`.
run_starts <- function(change, p) {
  if (change$from <= change$to) {
    return(c(p$chars[change$from], p$chars[change$to] + 1L))
  }
  if (change$side == "end") {
    return(integer(0))
  }
  return(p$chars[change$char] + (change$side == "after"))
}

# `p` with a new run at each of the leaves `starts`, where a run goes over it. The two runs
# have the same format. A tracked change of the format is then there twice, so the second one
# gets a new id.
split_runs <- function(p, starts, ids) {
  run <- p$run
  starts <- sort(unique(starts), decreasing = TRUE)
  starts <- starts[starts > 1 & starts <= length(run)]
  for (leaf in starts[run[starts] == run[starts - 1L]]) {
    before <- p$nodes[[leaf - 1L]]
    second <- split_parent(before)
    for (old in xml2::xml_find_all(second, "w:rPr/w:rPrChange")) {
      xml2::xml_set_attr(old, "w:id", ids())
    }
  }
  return(reread(p))
}

# Splits the parent of `node` after `node`, and returns the second half. The first half keeps
# its nodes. The format of a run goes into both halves.
split_parent <- function(node) {
  parent <- xml2::xml_parent(node)
  keep <- 1 + xml2::xml_find_num(node, "count(preceding-sibling::*)")
  xml2::xml_add_sibling(parent, parent)
  second <- next_element(parent)
  xml2::xml_remove(xml2::xml_find_all(
    parent,
    sprintf("*[position()>%d]", as.integer(keep))
  ))
  xml2::xml_remove(xml2::xml_find_all(
    second,
    sprintf("*[position()<=%d][not(self::w:rPr)]", as.integer(keep))
  ))
  return(second)
}

# Changing -----------------------------------------------------------------------

# Makes the one change `change` of edit_paragraph(). Each run of `p` is inside it or outside.
make_change <- function(p, change, who, ids) {
  runs <- changed_runs(p, change)
  anchor <- if (change$side != "end") {
    xml2::xml_parent(p$nodes[[p$chars[change$char]]])
  }
  if (!change$own) {
    last <- NULL
    for (run in runs) {
      last <- delete_run(run, last, who, ids)
    }
    if (!is.null(last)) {
      anchor <- last
    }
  }
  if (nzchar(change$new)) {
    insert_text(p$node, change, anchor, who, ids)
  }
  if (change$own) {
    for (run in runs) {
      remove_inserted(run)
    }
  }
  return(invisible(NULL))
}

# The runs of `p` whose text goes with `change`.
changed_runs <- function(p, change) {
  if (change$from > change$to) {
    return(list())
  }
  leaves <- unique(p$chars[change$from:change$to])
  return(lapply(leaves[!duplicated(p$run[leaves])], function(leaf) {
    return(xml2::xml_parent(p$nodes[[leaf]]))
  }))
}

# Removes the run `run` of an own insertion, and the insertion when nothing is left in it. An
# empty w:ins elsewhere, such as in the properties of a paragraph, marks an inserted paragraph.
remove_inserted <- function(run) {
  insertion <- xml2::xml_find_first(run, "parent::w:ins")
  xml2::xml_remove(run)
  if (!is_absent(insertion) && xml2::xml_length(insertion) == 0) {
    xml2::xml_remove(insertion)
  }
  return(invisible(NULL))
}

# The attributes of a tracked change of `who`.
change_marks <- function(who, ids) {
  return(c("w:id" = ids(), "w:author" = who$author, "w:date" = who$date))
}

# Adds the element `tag` with the attributes `marks` as the last child of `parent`, and
# returns it. xml2 finds the namespace of an attribute only on a node that is in the tree.
new_child <- function(parent, tag, marks = character(0)) {
  xml2::xml_add_child(parent, tag)
  return(with_marks(xml2::xml_find_first(parent, "*[last()]"), marks))
}

# The same beside `node`, on the side `side`, "after" or "before".
new_sibling <- function(node, tag, marks, side = "after") {
  xml2::xml_add_sibling(node, tag, .where = side)
  axis <- if (side == "after") "following" else "preceding"
  new <- xml2::xml_find_first(node, paste0(axis, "-sibling::*[1]"))
  return(with_marks(new, marks))
}

with_marks <- function(node, marks) {
  for (name in names(marks)) {
    xml2::xml_set_attr(node, name, marks[[name]])
  }
  return(node)
}

# Puts the run `run` into a tracked deletion, and returns the deletion. A run directly after
# the deletion `last` goes into that one.
delete_run <- function(run, last, who, ids) {
  before <- xml2::xml_find_first(run, "preceding-sibling::*[1][self::w:del]")
  is_last <- !is.null(last) &&
    identical(xml2::xml_attr(before, "id"), xml2::xml_attr(last, "id"))
  if (!is_last) {
    before <- new_sibling(run, "w:del", change_marks(who, ids), "before")
  }
  xml2::xml_add_child(before, run)
  xml2::xml_remove(run)
  xml2::xml_set_name(xml2::xml_find_all(before, "w:r/w:t"), "delText")
  return(before)
}

# Inserts the new text of `change` beside the run or the deletion `anchor`, or at the end of
# the paragraph `node`. It is a tracked insertion, but in an earlier insertion of the author
# it is part of that one.
insert_text <- function(node, change, anchor, who, ids) {
  marks <- change_marks(who, ids)
  if (change$side == "end") {
    new <- new_child(node, "w:ins", marks)
  } else {
    if (!change$own) {
      anchor <- outside_insertion(anchor, change$side, ids)
    }
    new <- new_sibling(anchor, "w:ins", marks, change$side)
  }
  signs <- strsplit(change$new, "")[[1]]
  group <- cumsum(c(TRUE, diff(change$format$which) != 0))
  for (k in unique(group)) {
    text <- paste(signs[group == k], collapse = "")
    add_run(
      new,
      text,
      change$format$nodes[[change$format$which[group == k][1]]]
    )
  }
  if (change$own) {
    unwrap(new)
  }
  return(invisible(NULL))
}

# The node beside which a new insertion goes, for a place on the side `side` of `node`. An
# insertion of another person around it ends there, and a second one with the same author and
# date goes on after it, as Word does it.
outside_insertion <- function(node, side, ids) {
  parent <- xml2::xml_parent(node)
  if (!identical(xml2::xml_name(parent), "ins")) {
    return(node)
  }
  axis <- if (side == "after") "following" else "preceding"
  beside <- xml2::xml_find_first(node, paste0(axis, "-sibling::*[1]"))
  if (!is_absent(beside)) {
    second <- split_parent(if (side == "after") node else beside)
    xml2::xml_set_attr(second, "w:id", ids())
    if (side == "before") {
      parent <- second
    }
  }
  return(outside_insertion(parent, side, ids))
}

# The formats of the characters `model` of `p`: a list with `nodes`, each format w:rPr or an
# absent node, and `which`, the one of each character.
formats_of <- function(p, model) {
  leaf <- p$chars[model]
  nodes <- lapply(unique(leaf), function(i) {
    if (is.na(i)) {
      return(xml2::xml_find_first(p$node, "self::none"))
    }
    return(xml2::xml_find_first(p$nodes[[i]], "parent::w:r/w:rPr"))
  })
  # Two runs with the same format give one run.
  text <- vapply(nodes, format_string, character(1))
  first <- match(text, text)
  return(list(nodes = nodes, which = first[match(leaf, unique(leaf))]))
}

# The format `node`, a w:rPr, as a string: without its tracked change, and without the language
# and the mark of a checked spelling, which a reader does not see.
format_string <- function(node) {
  if (is_absent(node)) {
    return("")
  }
  unseen <- "self::w:rPrChange or self::w:lang or self::w:noProof"
  parts <- xml2::xml_find_all(node, paste0("*[not(", unseen, ")]"))
  return(paste(as.character(parts), collapse = ""))
}

# Adds a run with the text `text` and the format `format`, a w:rPr or none, to `parent`. A
# tracked change of the format is a change of another text, so it stays out.
add_run <- function(parent, text, format = NULL) {
  run <- new_child(parent, "w:r")
  add_format(run, format)
  pieces <- regmatches(text, gregexpr("[\t\u2011]|[^\t\u2011]+", text))[[1]]
  for (piece in pieces) {
    if (piece == "\t") {
      xml2::xml_add_child(run, "w:tab")
    } else if (piece == "\u2011") {
      xml2::xml_add_child(run, "w:noBreakHyphen")
    } else {
      xml2::xml_add_child(run, "w:t", piece, "xml:space" = "preserve")
    }
  }
  return(invisible(run))
}

# Adds the format `format` to the run `run`, without its tracked change.
add_format <- function(run, format) {
  if (!is.null(format) && !is_absent(format)) {
    xml2::xml_add_child(run, format)
    xml2::xml_remove(xml2::xml_find_all(run, "w:rPr/w:rPrChange"))
  }
  return(invisible(NULL))
}

# Puts the children of `node` in its place.
unwrap <- function(node) {
  for (child in xml2::xml_children(node)) {
    xml2::xml_add_sibling(node, child, .where = "before")
  }
  xml2::xml_remove(node)
  return(invisible(NULL))
}

# The bytes of the XML document `doc`. xml2 declares a prefix again on each node that it
# copies. NSCLEAN takes these away.
clean_bytes <- function(doc) {
  options <- c("NOBLANKS", "NSCLEAN")
  return(xml_bytes(xml2::read_xml(xml_bytes(doc), options = options)))
}
