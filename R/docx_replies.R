# The replies that track_edits() writes to the comments of a coauthor's .docx. Word keeps a
# thread in four parts: the text, the thread, a second id of each comment, and the people.

word14 <- "http://schemas.microsoft.com/office/word/2010/wordml"
word15 <- "http://schemas.microsoft.com/office/word/2012/wordml"
word16 <- "http://schemas.microsoft.com/office/word/2016/wordml/cid"
compatibility <- "http://schemas.openxmlformats.org/markup-compatibility/2006"

# The parts beside word/comments.xml: the root of an empty one, the type of its relationship
# and its content type.
reply_parts <- list(
  commentsExtended = list(
    root = paste0("<w15:commentsEx xmlns:w15=\"", word15, "\"/>"),
    type = "http://schemas.microsoft.com/office/2011/relationships/commentsExtended",
    content_type = "commentsExtended+xml"
  ),
  commentsIds = list(
    root = paste0("<w16cid:commentsIds xmlns:w16cid=\"", word16, "\"/>"),
    type = "http://schemas.microsoft.com/office/2016/09/relationships/commentsIds",
    content_type = "commentsIds+xml"
  ),
  people = list(
    root = paste0("<w15:people xmlns:w15=\"", word15, "\"/>"),
    type = "http://schemas.microsoft.com/office/2011/relationships/people",
    content_type = "people+xml"
  )
)

# The comments of `x`, a value of open_docx(): a data.frame with `id`, `text`, `author`,
# `date`, `para`, the id of the last paragraph, which names the comment in the other parts,
# `parent`, the id of the comment that it replies to, or NA, and `top`, the row of the first
# comment of its thread.
comment_table <- function(x) {
  nodes <- comment_nodes(x)
  last <- xml2::xml_find_first(nodes, "w:p[last()]")
  para <- as.character(xml2::xml_attr(last, "paraId"))
  text <- vapply(
    nodes,
    function(node) {
      lines <- vapply(
        xml2::xml_find_all(node, "w:p"),
        visible_text,
        character(1)
      )
      return(squeeze_space(paste(lines, collapse = " ")))
    },
    character(1)
  )
  id <- as.character(xml2::xml_attr(nodes, "id"))
  threads <- part_entries(x, "commentsExtended")
  above <- xml2::xml_attr(threads, "paraIdParent")
  above <- above[match(
    para,
    xml2::xml_attr(threads, "paraId"),
    incomparables = NA
  )]
  above <- match(above, para, incomparables = NA)
  return(data.frame(
    id = id,
    text = text,
    author = as.character(xml2::xml_attr(nodes, "author")),
    date = as.character(xml2::xml_attr(nodes, "date")),
    para = para,
    parent = id[above],
    top = first_of_thread(above)
  ))
}

# The row of the first comment of the thread of each comment. `parent` has the row of the
# comment that each one replies to, or NA. Word has one level, but another program can write a
# reply to a reply. In a circle, each comment is a thread of its own.
first_of_thread <- function(parent) {
  top <- seq_along(parent)
  for (i in seq_along(parent)) {
    above <- parent[top]
    top <- ifelse(is.na(above), top, above)
  }
  return(as.integer(ifelse(is.na(parent[top]), top, seq_along(parent))))
}

comment_nodes <- function(x) {
  if (length(x$comments) == 0) {
    return(xml2::xml_children(xml2::read_xml("<none/>")))
  }
  return(xml2::xml_find_all(x$docs[[x$comments]], "/*/w:comment"))
}

# The entries of the part of the kind `kind` of `x`, such as "commentsExtended".
part_entries <- function(x, kind) {
  part <- related_parts(x$parts, kind)
  if (length(part) == 0) {
    return(xml2::xml_children(xml2::read_xml("<none/>")))
  }
  doc <- x$docs[[part[1]]]
  if (is.null(doc)) {
    doc <- read_part(x$parts[[part[1]]])
  }
  return(xml2::xml_children(doc))
}

# The row of the comment of `comments`, a value of comment_table(), with the text `text` or,
# without one, with a text that starts so: a list with `row`, or with `problem`.
find_comment <- function(text, comments) {
  text <- squeeze_space(text)
  found <- which(comments$text == text)
  if (length(found) == 0) {
    found <- which(startsWith(comments$text, text))
  }
  if (length(found) == 1) {
    return(list(row = found))
  }
  if (length(found) == 0) {
    return(list(
      problem = "no comment of the document has this text or starts with it."
    ))
  }
  return(list(
    problem = paste0(
      length(found),
      " comments have this text or start with it. Give more of the text."
    )
  ))
}

# `x` with the replies `replies`: a list of lists with `id`, that of the comment, and `reply`.
add_replies <- function(x, replies, who, ids) {
  for (kind in names(reply_parts)) {
    x <- with_reply_part(x, kind)
  }
  for (reply in replies) {
    add_reply(x, reply, who, ids)
  }
  add_person(x, who$author)
  return(x)
}

# `x` with the XML of the part of the kind `kind`, a new and empty one when it has none.
with_reply_part <- function(x, kind) {
  part <- related_parts(x$parts, kind)[1]
  if (is.na(part)) {
    new <- reply_parts[[kind]]
    got <- add_word_part(
      x$parts,
      paste0("word/", kind, "%s.xml"),
      new$root,
      new$type,
      new$content_type,
      first = ""
    )
    x$parts <- got$parts
    part <- got$part
  }
  x$docs[[part]] <- read_part(x$parts[[part]])
  x$reply_docs[[kind]] <- part
  return(x)
}

# Adds one reply to the XML of `x`. Word has threads of one level, so a reply to a reply goes
# to the first comment of the thread.
add_reply <- function(x, reply, who, ids) {
  comments <- comment_table(x)
  row <- comments$top[match(reply$id, comments$id)]
  nodes <- comment_nodes(x)
  parent <- nodes[[row]]
  thread <- comments$id[comments$top == row]
  doc <- x$docs[[x$comments]]
  w14 <- declared_prefix(doc, word14, "w14")
  parent_para <- comments$para[row]
  if (is.na(parent_para)) {
    parent_para <- free_hex(x, "paraId")
    last <- xml2::xml_find_first(parent, "w:p[last()]")
    xml2::xml_set_attr(last, paste0(w14, ":paraId"), parent_para)
  }
  para <- free_hex(x, "paraId")
  id <- ids()
  new <- write_comment(doc, parent, id, reply$reply, who)
  xml2::xml_set_attr(new, paste0(w14, ":paraId"), para)
  enter_thread(x, parent_para, para)
  anchor_reply(x, thread, id)
  return(invisible(NULL))
}

# Adds the comment `id` with the text `text` to the document `doc` of the comments, one
# paragraph for each line, also an empty one, and returns the last one. It has the styles of the comment `parent`.
write_comment <- function(doc, parent, id, text, who) {
  words <- strsplit(who$author, "[\\s.-]+", perl = TRUE)[[1]]
  marks <- c(
    "w:id" = id,
    "w:author" = who$author,
    "w:date" = who$date,
    "w:initials" = paste(substr(words, 1, 1), collapse = "")
  )
  comment <- new_child(xml2::xml_root(doc), "w:comment", marks)
  style <- xml2::xml_find_first(parent, "w:p/w:pPr/w:pStyle")
  mark <- xml2::xml_find_first(parent, ".//w:r[w:annotationRef]/w:rPr")
  # A block of YAML ends with a line break, so empty lines at the end carry no intent.
  lines <- strsplit(sub("\n+$", "", text), "\n")[[1]]
  for (i in seq_along(lines)) {
    paragraph <- new_child(comment, "w:p")
    if (!is_absent(style)) {
      xml2::xml_add_child(new_child(paragraph, "w:pPr"), style)
    }
    if (i == 1) {
      run <- add_run(paragraph, "", mark)
      xml2::xml_add_child(run, "w:annotationRef")
    }
    if (nzchar(lines[i])) {
      add_run(paragraph, lines[i])
    }
  }
  return(paragraph)
}

# Enters the reply with the paragraph `para` to the comment with the paragraph `parent` into
# the parts of the threads and of the ids.
enter_thread <- function(x, parent, para) {
  threads <- x$docs[[x$reply_docs[["commentsExtended"]]]]
  w15 <- declared_prefix(threads, word15, "w15")
  known <- xml2::xml_attr(xml2::xml_children(threads), "paraId")
  add <- function(doc, tag, prefix, ...) {
    values <- c(...)
    names(values) <- paste0(prefix, ":", names(values))
    return(new_child(xml2::xml_root(doc), paste0(prefix, ":", tag), values))
  }
  if (!parent %in% known) {
    add(threads, "commentEx", w15, paraId = parent, done = "0")
  }
  marks <- c(paraId = para, paraIdParent = parent, done = "0")
  add(threads, "commentEx", w15, marks)
  second <- x$docs[[x$reply_docs[["commentsIds"]]]]
  w16 <- declared_prefix(second, word16, "w16cid")
  known <- xml2::xml_attr(xml2::xml_children(second), "paraId")
  for (one in setdiff(c(parent, para), known)) {
    durable <- free_hex(x, "durableId")
    add(second, "commentId", w16, paraId = one, durableId = durable)
  }
  return(invisible(NULL))
}

# Puts the marks of the reply `id` beside those of the last comment of `thread` in the text.
anchor_reply <- function(x, thread, id) {
  same <- paste0("@w:id='", thread, "'", collapse = " or ")
  last <- function(doc, tag) {
    found <- xml2::xml_find_all(doc, paste0("//w:", tag, "[", same, "]"))
    return(if (length(found) > 0) found[[length(found)]])
  }
  for (doc in x$docs[x$stories]) {
    reference <- last(doc, "commentReference")
    if (is.null(reference)) {
      next
    }
    start <- last(doc, "commentRangeStart")
    run <- xml2::xml_parent(reference)
    mark <- c("w:id" = id)
    new <- new_sibling(run, "w:r", NULL)
    add_format(new, xml2::xml_find_first(run, "w:rPr"))
    new_child(new, "w:commentReference", mark)
    if (!is.null(start)) {
      new_sibling(start, "w:commentRangeStart", mark)
      new_sibling(run, "w:commentRangeEnd", mark)
    }
    return(invisible(NULL))
  }
  return(invisible(NULL))
}

# Adds `author` to the people of the file. A name without an account has the provider "None".
add_person <- function(x, author) {
  people <- x$docs[[x$reply_docs[["people"]]]]
  if (author %in% xml2::xml_attr(xml2::xml_children(people), "author")) {
    return(invisible(NULL))
  }
  w15 <- declared_prefix(people, word15, "w15")
  name <- function(x) return(paste0(w15, ":", x))
  marks <- stats::setNames(author, name("author"))
  person <- new_child(xml2::xml_root(people), name("person"), marks)
  marks <- stats::setNames(c("None", author), name(c("providerId", "userId")))
  new_child(person, name("presenceInfo"), marks)
  return(invisible(NULL))
}

# The prefix of the namespace `uri` in the root of `doc`. Without one, the root gets
# `prefix`, and w14 also a mark that an older program can ignore it.
declared_prefix <- function(doc, uri, prefix) {
  ns <- xml2::xml_ns(doc)
  given <- names(ns)[ns == uri]
  if (length(given) > 0) {
    return(given[1])
  }
  root <- xml2::xml_root(doc)
  xml2::xml_set_attr(root, paste0("xmlns:", prefix), uri)
  if (prefix == "w14") {
    mc <- declared_prefix(doc, compatibility, "mc")
    old <- xml2::xml_attr(root, "Ignorable")
    value <- paste(c(old[!is.na(old)], prefix), collapse = " ")
    xml2::xml_set_attr(root, paste0(mc, ":Ignorable"), value)
  }
  return(prefix)
}

# A new value of the attribute `name`, such as "paraId": 8 hex digits below 80000000 that no
# part of `x` has. The first free one is the same in each run.
free_hex <- function(x, name) {
  path <- paste0("//@*[local-name()='", name, "']")
  used <- lapply(x$docs, function(doc) {
    return(xml2::xml_text(xml2::xml_find_all(doc, path)))
  })
  # Other parts have such ids too, such as word/numbering.xml.
  others <- x$parts[grepl("[.]xml$", names(x$parts))]
  others <- others[setdiff(names(others), names(x$docs))]
  more <- lapply(others, function(part) {
    text <- styles_text(part)
    found <- gregexpr(paste0(name, "=\"[0-9A-Fa-f]+"), text, useBytes = TRUE)
    return(sub(".*\"", "", regmatches(text, found)[[1]]))
  })
  used <- toupper(c(unlist(used), unlist(more)))
  new <- sprintf("%08X", 0x10000000L + seq_len(length(used) + 1L))
  return(setdiff(new, used)[1])
}
