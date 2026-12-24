# The text of a coauthor's .docx for track_edits(): its paragraphs as a reader sees them, and
# the smallest change of whole words that each item of the edits file asks for.

# The tags of a tracked change. Each one has an id.
revision_tags <- c(
  "ins",
  "del",
  "moveFrom",
  "moveTo",
  "rPrChange",
  "pPrChange",
  "sectPrChange",
  "tblPrChange",
  "tblPrExChange",
  "tblGridChange",
  "trPrChange",
  "tcPrChange",
  "numberingChange",
  "cellIns",
  "cellDel",
  "cellMerge"
)
revision_path <- paste0("//w:", revision_tags, collapse = " | ")

# The elements of a run that are no text and that a reader does not see.
unseen_signs <- c(
  "lastRenderedPageBreak",
  "softHyphen",
  "commentReference",
  "annotationRef"
)
text_signs <- c("t", "tab", "noBreakHyphen", "br", "cr", "ptab")
note_marks <- c(
  "footnoteReference",
  "endnoteReference",
  "footnoteRef",
  "endnoteRef"
)

# The elements around runs whose text no edit changes, and their names in a message.
closed_elements <- c(
  hyperlink = "a hyperlink",
  sdt = "a content control",
  fldSimple = "a field",
  moveTo = "text that a person moved"
)

# A word: letters and digits, also with one sign inside, such as "long-term", "1.21" and
# "author's". Each other character is a word of its own.
word_pattern <- paste0(
  "[\\p{L}\\p{N}\\p{M}_]+(?:[.,'\u2019\u2010\u2011-][\\p{L}\\p{N}\\p{M}_]+)*|(?s:.)"
)

# The file ----------------------------------------------------------------------

# The .docx `file`: a list with `file`, its name, `parts`, the bytes of each part, `stories`,
# the names of the parts with text, `comments`, the name of the part of the comments or none,
# `docs`, the XML of these parts, `looks`, the value of style_looks(), `repeated`,
# TRUE when an id is there twice, and `renewed`, the parts where unique_ids() changed an id.
open_docx <- function(file) {
  folder <- tempfile("open_docx")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  names <- tryCatch(
    zip::zip_list(file)$filename,
    error = function(e) return(character(0))
  )
  names <- names[!grepl("/$", names)]
  if (!all(c("word/document.xml", "[Content_Types].xml") %in% names)) {
    stop(
      basename(file),
      " is no .docx file with the part word/document.xml. Open it in Word, and save it ",
      "as .docx.",
      call. = FALSE
    )
  }
  parts <- styles_read_parts(file, names, folder)
  stories <- c(
    "word/document.xml",
    related_parts(parts, c("header", "footer", "footnotes", "endnotes"))
  )
  comments <- utils::head(related_parts(parts, "comments"), 1)
  read <- c(stories, comments)
  docs <- lapply(read, function(part) {
    return(read_word_part(parts[[part]], part, basename(file)))
  })
  names(docs) <- read
  x <- list(
    file = basename(file),
    parts = parts,
    stories = stories,
    comments = comments,
    docs = docs,
    looks = style_looks(parts, basename(file))
  )
  x$repeated <- anyDuplicated(docx_ids(x)) > 0
  x$renewed <- unique_ids(x)
  return(x)
}

# The ids of the comments and of the tracked changes of `x`, a value of open_docx().
docx_ids <- function(x) {
  comments <- lapply(x$docs[x$comments], function(doc) {
    return(xml2::xml_attr(xml2::xml_find_all(doc, "//w:comment"), "id"))
  })
  changes <- lapply(x$docs, function(doc) {
    return(xml2::xml_attr(xml2::xml_find_all(doc, revision_path), "id"))
  })
  out <- unlist(c(comments, changes), use.names = FALSE)
  return(as.character(out[!is.na(out)]))
}

# A function that gives a new id at each call: one above each id of `x`, also those of
# bookmarks and of other marks.
new_ids <- function(x) {
  used <- lapply(x$docs, function(doc) {
    return(xml2::xml_text(xml2::xml_find_all(doc, "//@w:id")))
  })
  used <- suppressWarnings(as.numeric(unlist(used)))
  last <- max(0, used[!is.na(used) & used < 2^31 - 1e6])
  return(function() {
    last <<- last + 1
    while (last %in% used) {
      last <<- last + 1
    }
    return(sprintf("%.0f", last))
  })
}

# Gives each tracked change of `x` whose id a comment or an earlier change has a new id, in
# the XML of `x`, and returns the names of the parts that changed. Such an id has no meaning
# outside the file: Word gives new ones each time it saves.
unique_ids <- function(x) {
  used <- docx_ids(x[c("docs", "comments")])
  if (!anyDuplicated(used)) {
    return(character(0))
  }
  ids <- new_ids(x)
  comments <- lapply(x$docs[x$comments], function(doc) {
    return(xml2::xml_attr(xml2::xml_find_all(doc, "//w:comment"), "id"))
  })
  seen <- unlist(comments, use.names = FALSE)
  changed <- character(0)
  for (part in names(x$docs)) {
    nodes <- xml2::xml_find_all(x$docs[[part]], revision_path)
    id <- xml2::xml_attr(nodes, "id")
    again <- !is.na(id) & (id %in% seen | duplicated(id))
    for (node in nodes[again]) {
      xml2::xml_set_attr(node, "w:id", ids())
    }
    seen <- c(seen, id)
    if (any(again)) {
      changed <- c(changed, part)
    }
  }
  return(changed)
}

# Styles -------------------------------------------------------------------------

# What the styles in `parts` say of the text that a reader sees. `script` is the w:vertAlign of
# each character style, and NA when it has none. `character` and `paragraph` are for the styles
# of this type, each a list with `hidden`, the value of w:vanish, and `levels`, the number of
# styles in the chain that set it. All are named by the id of the style. `default` is the id of
# the style of a paragraph that names none or an absent one.
style_looks <- function(parts, file) {
  part <- related_parts(parts, "styles")[1]
  if (is.na(part)) {
    none <- stats::setNames(logical(0), character(0))
    none <- list(hidden = none, levels = none)
    return(list(
      script = none$hidden,
      character = none,
      paragraph = none,
      default = NA_character_
    ))
  }
  doc <- read_word_part(parts[[part]], part, file)
  characters <- xml2::xml_find_all(doc, "//w:style[@w:type='character']")
  paragraphs <- paragraph_styles(doc)
  is_default <- xml2::xml_attr(paragraphs, "default") %in% c("1", "true", "on")
  script <- xml2::xml_find_first(characters, "w:rPr/w:vertAlign")
  script <- inherited(xml2::xml_attr(script, "val"), characters)
  return(list(
    script = script,
    character = hidden_styles(characters),
    paragraph = hidden_styles(paragraphs),
    default = xml2::xml_attr(paragraphs, "styleId")[is_default][1]
  ))
}

# For each of the nodes `styles`: `hidden` and `levels`, as style_looks() gives them.
hidden_styles <- function(styles) {
  vanish <- xml2::xml_find_first(styles, "w:rPr/w:vanish")
  sets <- !is.na(xml2::xml_name(vanish))
  hidden <- inherited(ifelse(sets, switched_on(vanish), NA), styles)
  return(list(
    hidden = stats::setNames(hidden %in% TRUE, names(hidden)),
    levels = stats::setNames(
      set_levels(sets, style_parents(styles)),
      names(hidden)
    )
  ))
}

# The number of styles in the chain of each one, itself included, for which `sets` is TRUE. In
# a circle a style counts more than once.
set_levels <- function(sets, parent) {
  out <- as.integer(sets)
  at <- seq_along(sets)
  for (i in seq_along(sets)) {
    at <- parent[at]
    out <- out + (sets[at] %in% TRUE)
  }
  return(out)
}

# TRUE for each run with the format of `formats`, nodes w:rPr or absent ones, that stands in
# superscript or subscript. The format of the run itself counts before that of its style.
is_script <- function(formats, looks, ns) {
  own <- xml2::xml_attr(xml2::xml_find_first(formats, "w:vertAlign", ns), "val")
  style <- xml2::xml_attr(xml2::xml_find_first(formats, "w:rStyle", ns), "val")
  value <- ifelse(is.na(own), looks$script[style], own)
  return(unname(value %in% c("superscript", "subscript")))
}

# How each of the leaves `nodes` of the paragraph `node` is hidden: "no", "yes" or "unsure".
# The run, its character style and the paragraph style can each set w:vanish, and so can each
# style that they are based on. Word turns the switch at each level. This function does not
# follow that, so with more than one level the result is "unsure".
hidden_kind <- function(node, nodes, looks, ns) {
  own <- xml2::xml_find_first(nodes, "parent::w:r/w:rPr/w:vanish", ns)
  style <- xml2::xml_find_first(nodes, "parent::w:r/w:rPr/w:rStyle", ns)
  style <- xml2::xml_attr(style, "val")
  around <- xml2::xml_find_first(node, "w:pPr/w:pStyle", ns)
  around <- xml2::xml_attr(around, "val")
  if (!around %in% names(looks$paragraph$levels)) {
    around <- looks$default
  }
  count <- function(levels) return(ifelse(is.na(levels), 0L, levels))
  levels <- !is.na(xml2::xml_name(own))
  levels <- levels + count(looks$character$levels[style])
  levels <- levels + count(looks$paragraph$levels[around])
  hidden <- switched_on(own) |
    looks$character$hidden[style] %in% TRUE |
    looks$paragraph$hidden[around] %in% TRUE
  return(unname(ifelse(levels > 1, "unsure", ifelse(hidden, "yes", "no"))))
}

# Paragraphs --------------------------------------------------------------------

# The paragraphs of a document. A second form of a text box, for old programs, has none.
paragraph_path <- "//w:p[not(ancestor::*[local-name()='Fallback'])]"

# Each paragraph of the documents `docs`, named by part, in order: a list of values of
# read_paragraph(), with `part` and `place`, its number in the part.
read_paragraphs <- function(docs, looks) {
  out <- lapply(names(docs), function(part) {
    nodes <- xml2::xml_find_all(docs[[part]], paragraph_path)
    field <- list(open = character(0), count = 0)
    # Without `ns`, each search of xml2 reads the whole document for its prefixes.
    ns <- xml2::xml_ns(docs[[part]])
    looks$hides <- any(
      looks$character$levels > 0,
      looks$paragraph$levels > 0
    ) ||
      !is_absent(xml2::xml_find_first(docs[[part]], "//w:r/w:rPr/w:vanish"))
    found <- vector("list", length(nodes))
    for (i in seq_along(nodes)) {
      found[[i]] <- read_paragraph(nodes[[i]], field, ns, looks)
      found[[i]]$part <- part
      found[[i]]$place <- i
      field <- found[[i]]$field
    }
    return(found)
  })
  return(unlist(out, recursive = FALSE))
}

# The paragraph `node`: a list with `node`, `leaves`, a data.frame with a row for each element
# of its runs, `nodes`, these elements, `text`, what a reader sees, `chars`, the leaf of each
# character of it, `start` and `field`, the fields that are open before and after it, `ns`,
# the prefixes of the document, and `looks`, the value of style_looks() with `hides`, FALSE when
# the document has no hidden text.
#
# A leaf has the kind "text", "unseen", "gone", for text that a person deleted, or "object",
# for each other one. `closed` is the element around it whose text no edit changes, `label`
# its name in a message, `author` that of the insertion around it, and `insertion`
# its path, because one author can have two of them side by side. `unsure` is TRUE for an object
# that is text which Word can show or hide.
read_paragraph <- function(node, field, ns, looks) {
  # A paragraph in a text box is also in the paragraph that holds the box.
  own <- paste0(
    "count(ancestor::w:p)=",
    xml2::xml_find_num(node, "count(ancestor-or-self::w:p)", ns)
  )
  nodes <- xml2::xml_find_all(
    node,
    paste0(
      ".//*[((parent::w:r and not(self::w:rPr)) or local-name()='oMath') and ",
      own,
      "]"
    ),
    ns
  )
  out <- list(
    node = node,
    nodes = nodes,
    start = field,
    ns = ns,
    looks = looks
  )
  if (length(nodes) == 0) {
    out$leaves <- data.frame(kind = character(0), text = character(0))
    return(c(out, list(text = "", chars = integer(0), field = field)))
  }
  name <- xml2::xml_name(nodes)
  around <- leaf_surroundings(node, nodes, ns)
  fields <- follow_fields(nodes, name, field)
  closed <- around$closed
  label <- around$label
  closed[fields$inside] <- paste("field", fields$number[fields$inside])
  label[fields$inside] <- closed_elements[["fldSimple"]]
  kind <- ifelse(name %in% text_signs, "text", "object")
  kind[name %in% unseen_signs] <- "unseen"
  unsure <- rep(FALSE, length(nodes))
  if (looks$hides) {
    hidden <- hidden_kind(node, nodes, looks, ns)
    unsure <- kind == "text" & hidden == "unsure" & !fields$code & !around$gone
    hidden <- kind == "text" & hidden != "no"
    kind[hidden] <- "object"
    label[hidden & is.na(label)] <- "hidden text"
  }
  kind[fields$code] <- "object"
  kind[around$gone] <- "gone"
  label[is.na(label) & name %in% note_marks] <- "a footnote mark"
  label[is.na(label) & kind == "object"] <- "a picture, an equation or a symbol"
  text <- sign_text(nodes, name)
  shown <- kind == "text"
  out$leaves <- data.frame(
    kind = kind,
    text = text,
    closed = closed,
    label = label,
    author = around$author,
    insertion = around$insertion,
    unsure = unsure
  )
  out$text <- paste(text[shown], collapse = "")
  out$chars <- rep(which(shown), nchar(text[shown]))
  out$field <- fields$field
  return(out)
}

# What is around each leaf of `nodes` in the paragraph `node`: `gone`, `closed`, `label` and
# `author`, as read_paragraph() gives them. Most paragraphs have nothing of the kind, and then one
# search is enough.
leaf_surroundings <- function(node, nodes, ns) {
  n <- length(nodes)
  is_closed <- paste0("self::w:", names(closed_elements), collapse = " or ")
  is_gone <- "self::w:del or self::w:moveFrom"
  any_one <- paste0("*[self::w:ins or ", is_gone, " or ", is_closed, "]")
  out <- list(
    gone = rep(FALSE, n),
    closed = rep(NA_character_, n),
    label = rep(NA_character_, n),
    author = rep(NA_character_, n),
    insertion = rep(NA_character_, n)
  )
  found <- xml2::xml_find_first(
    node,
    paste0("(.//", any_one, "|ancestor::", any_one, ")[1]"),
    ns
  )
  if (is_absent(found)) {
    return(out)
  }
  near <- function(path) return(xml2::xml_find_first(nodes, path, ns))
  around <- near(paste0("ancestor::*[", is_closed, "][last()]"))
  out$label <- unname(closed_elements[xml2::xml_name(around)])
  # A subset of a set of nodes in xml2 has each node once, so this takes each path first.
  out$closed <- ifelse(is.na(out$label), NA, xml2::xml_path(around))
  gone <- near(paste0("ancestor::*[", is_gone, "][1]"))
  out$gone <- !is.na(xml2::xml_name(gone))
  insertion <- near("ancestor::w:ins[1]")
  out$author <- xml2::xml_attr(insertion, "author")
  out$insertion <- xml2::xml_path(insertion)
  return(out)
}

# `p` with the number of the run of each leaf, as `run`.
with_run_numbers <- function(p) {
  first <- xml2::xml_find_first(
    p$nodes,
    "self::*[not(parent::w:r) or not(preceding-sibling::*[not(self::w:rPr)])]"
  )
  p$run <- cumsum(!is.na(xml2::xml_name(first)))
  return(p)
}

# The fields around the leaves `nodes` with the names `name`: `inside`, TRUE in a field,
# `code`, TRUE in the part that a reader does not see, `number`, that of the outer field, and
# `field`, the state after them. `field` is the state before them: `open`, "code" or "result"
# for each open field, and `count`, the number of outer fields so far.
follow_fields <- function(nodes, name, field) {
  n <- length(nodes)
  type <- xml2::xml_attr(nodes, "fldCharType")
  type[name != "fldChar"] <- NA
  if (all(is.na(type)) && length(field$open) == 0) {
    none <- rep(FALSE, n)
    return(list(inside = none, code = none, number = rep(0, n), field = field))
  }
  inside <- code <- logical(n)
  number <- numeric(n)
  open <- field$open
  count <- field$count
  for (i in seq_len(n)) {
    if (type[i] %in% "begin") {
      count <- count + (length(open) == 0)
      open <- c(open, "code")
    } else if (type[i] %in% "separate" && length(open) > 0) {
      open[length(open)] <- "result"
    }
    inside[i] <- length(open) > 0
    code[i] <- "code" %in% open
    number[i] <- count
    if (type[i] %in% "end") {
      open <- utils::head(open, -1)
    }
  }
  field <- list(open = open, count = count)
  return(list(inside = inside, code = code, number = number, field = field))
}

# The text of each leaf of `nodes` with the names `name`. Word shows the white space at the
# ends of w:t only with xml:space="preserve".
sign_text <- function(nodes, name) {
  text <- rep("", length(nodes))
  is_text <- name %in% c("t", "delText")
  text[is_text] <- xml2::xml_text(nodes[is_text])
  trimmed <- is_text & !xml2::xml_attr(nodes, "space") %in% "preserve"
  text[trimmed] <- gsub("^[ \t\r\n]+|[ \t\r\n]+$", "", text[trimmed])
  text[name == "tab"] <- "\t"
  text[name == "noBreakHyphen"] <- "\u2011"
  text[name %in% c("br", "cr", "ptab")] <- "\n"
  return(text)
}

# Finding ------------------------------------------------------------------------

# The place of each character where `find` starts in the string `text`, also where two of
# them overlap.
text_places <- function(find, text) {
  out <- integer(0)
  at <- regexpr(find, text, fixed = TRUE)[1]
  while (at > 0) {
    out <- c(out, sum(utils::tail(out, 1)) + at)
    rest <- substring(text, utils::tail(out, 1) + 1L)
    at <- regexpr(find, rest, fixed = TRUE)[1]
  }
  return(out)
}

# The text `x` with one sign for those that look alike in Word.
alike_signs <- function(x) {
  x <- gsub("[\u00a0\u2007\u2009\u202f\t]", " ", x)
  x <- gsub("[\u2010\u2011]", "-", x)
  x <- gsub("[\u2018\u2019]", "'", x)
  return(gsub("[\u201c\u201d]", "\"", x))
}

# The one place of the string `find` in `paragraphs`: a list with `paragraph`, its number, and
# `at`, the first character. Else a list with `problem`, for a message.
find_once <- function(find, paragraphs) {
  for (p in paragraphs) {
    if (any(p$leaves$unsure) && is_unsure_match(find, p$leaves)) {
      return(list(problem = unsure_text))
    }
  }
  text <- vapply(paragraphs, function(p) return(p$text), character(1))
  holds <- which(grepl(find, text, fixed = TRUE))
  at <- lapply(text[holds], function(x) return(text_places(find, x)))
  count <- sum(lengths(at))
  if (count == 0) {
    return(list(problem = absent_problem(find, text, paragraphs)))
  }
  if (count > 1) {
    return(list(
      problem = paste0(
        "the text is there ",
        count,
        " times. Give more of the text around it, so that it is there once."
      )
    ))
  }
  box <- "ancestor::*[local-name()='txbxContent']"
  if (!is_absent(xml2::xml_find_first(paragraphs[[holds]]$node, box))) {
    return(list(problem = "the text is in a text box. Edit it in Word."))
  }
  return(list(paragraph = holds, at = at[[1]]))
}

beside_unsure_text <- paste0(
  "the change stands directly beside text that Word can show or hide: more than one of the run ",
  "and its styles set hidden text. Edit it in Word."
)
unsure_text <- paste0(
  "the text goes over text, or is there again in text, that Word can show or hide: more than ",
  "one of the run and its styles set hidden text. Edit it in Word, or give more of the text ",
  "around it."
)

# TRUE when `find` can be in a paragraph with the leaves `leaves` in a way that needs a leaf that
# is `unsure`: it is in the match, or it stands inside the match and is left out. Each such leaf
# can be there or not, so the search follows both ways at the same time. `at` has TRUE for each
# number of signs of `find` that can match up to here, from 0, in the first row without such a
# leaf and in the second row with one.
is_unsure_match <- function(find, leaves) {
  signs <- strsplit(find, "")[[1]]
  n <- length(signs)
  at <- matrix(FALSE, 2, n + 1)
  for (i in which(leaves$kind == "text" | leaves$unsure)) {
    unsure <- leaves$unsure[i]
    skipped <- at
    if (unsure) {
      skipped[2, ] <- at[1, ] | at[2, ]
      skipped[1, ] <- FALSE
      at <- skipped
    }
    for (sign in strsplit(leaves$text[i], "")[[1]]) {
      at[1 + unsure, 1] <- TRUE
      fits <- rep(signs == sign, each = 2)
      at <- cbind(FALSE, at[, seq_len(n), drop = FALSE] & fits)
      if (at[2, n + 1]) {
        return(TRUE)
      }
    }
    if (unsure) {
      at <- at | skipped
    }
  }
  return(FALSE)
}

# Why the string `find` is in no paragraph of `paragraphs` with the texts `text`.
absent_problem <- function(find, text, paragraphs) {
  with_gone <- vapply(
    paragraphs,
    function(p) {
      seen <- p$leaves$kind %in% c("text", "gone")
      return(paste(p$leaves$text[seen], collapse = ""))
    },
    character(1)
  )
  if (any(grepl(find, with_gone, fixed = TRUE))) {
    return(
      "the text is in a tracked deletion, and no edit changes deleted text."
    )
  }
  if (any(grepl(alike_signs(find), alike_signs(text), fixed = TRUE))) {
    return(paste0(
      "the text is there only with other signs, such as a non-breaking space, a ",
      "non-breaking hyphen or a curly quote. Copy it from the Word file."
    ))
  }
  if (grepl(find, paste(text, collapse = ""), fixed = TRUE)) {
    return(
      "the text goes over more than one paragraph. Give an item for each one."
    )
  }
  return("the text is not in the document.")
}

# The change ---------------------------------------------------------------------

# The change of the paragraph `p` that puts `replace` in place of `find` at the character
# `at`, for `author`: a list with
# - `from` and `to`, the characters that go. `to` is `from` - 1 for an insertion.
# - `new`, the text that comes, and `model`, the character whose format each character of
#   it takes.
# - `side`, "after" or "before" the character `char`, or "end", that of the paragraph.
# - `own`, TRUE when the change stands in an earlier insertion of `author`.
# Or a list with `problem`.
plan_change <- function(p, at, find, replace, author) {
  p$context <- char_context(p)
  range <- changed_range(p, at, find, replace)
  if (!is.null(range$problem)) {
    return(range)
  }
  if (is_beside_unsure(p, range$from, range$to)) {
    return(list(problem = beside_unsure_text))
  }
  if (range$from <= range$to) {
    leaves <- seq(p$chars[range$from], p$chars[range$to])
    label <- closed_label(p, leaves)
    place <- list(side = "after", char = range$to)
    around <- p$chars[range$from:range$to]
  } else {
    place <- insertion_place(p, range$to, range$new)
    label <- place$label
    # Beside an own insertion, the new text is a tracked change of its own.
    around <- c(NA, p$chars)[c(range$to, range$from) + 1L]
  }
  if (!is.null(label)) {
    return(list(
      problem = paste0(
        "the change is in ",
        label,
        " or goes over it. Edit it in Word, or give an item for the text on each side."
      )
    ))
  }
  is_own <- p$leaves$author[around] %in% author
  own <- unique(ifelse(is_own, p$leaves$insertion[around], ""))
  if (range$from <= range$to && length(own) > 1) {
    return(list(
      problem = paste0(
        "the change goes over the border of an earlier insertion of ",
        author,
        ". Give an item for the text on each side of the border."
      )
    ))
  }
  range$side <- place$side
  range$char <- place$char
  range$own <- all(is_own) && length(own) == 1 && place$side != "end"
  return(with_model(p, range))
}

# TRUE when uncertain text stands directly before the character `from` of `p` or directly after
# the character `to`. It is not in `p$chars`, so each other look at a neighbour passes over it.
# Deleted text, hidden text and marks between the two are no characters that a reader sees.
is_beside_unsure <- function(p, from, to) {
  # The leaf of each character, with one more before the first and one after the last.
  leaf <- c(0L, p$chars, nrow(p$leaves) + 1L)
  unsure <- which(p$leaves$unsure & nzchar(p$leaves$text))
  between <- function(left) {
    return(any(unsure > leaf[left + 1L] & unsure < leaf[left + 2L]))
  }
  return(between(from - 1L) || between(to))
}

# What a reader sees of the place of each character of `p`, as `all`: its format, the insertion
# or the closed element around it, and the number of objects before it. Two characters with the
# same text and context are the same for a reader. `format` is the format alone, and `script`
# TRUE for superscript and subscript.
char_context <- function(p) {
  objects <- cumsum(p$leaves$kind == "object")
  format <- rep("", nrow(p$leaves))
  script <- rep(FALSE, nrow(p$leaves))
  for (i in unique(p$chars)) {
    node <- xml2::xml_find_first(p$nodes[[i]], "parent::w:r/w:rPr", p$ns)
    format[i] <- format_string(node)
    script[i] <- is_script(node, p$looks, p$ns)
  }
  context <- paste(p$leaves$insertion, p$leaves$closed, objects, format)
  return(list(
    all = context[p$chars],
    format = format[p$chars],
    script = script[p$chars]
  ))
}

# The name of the first of the leaves `leaves` of `p` that no edit changes, or NULL.
closed_label <- function(p, leaves) {
  rows <- p$leaves[leaves, ]
  bad <- rows$kind == "object" | (rows$kind == "text" & !is.na(rows$closed))
  return(if (any(bad)) rows$label[bad][1])
}

# The smallest change of whole words, as `from`, `to` and `new`, or `problem`. The start and the
# end of `find` can stand inside a word of the paragraph, and then the whole word changes. A
# change of the format ends a word. The common words at the start and at the end stay.
changed_range <- function(p, at, find, replace) {
  end <- at + nchar(find) - 1L
  words <- split_words(p$text)
  last <- cumsum(nchar(words))
  first <- last - nchar(words) + 1L
  context <- p$context$all
  same <- function(chars, as) return(all(context[chars] == context[as]))
  from <- first[first <= at & last >= at]
  if (!same(from:at, at)) {
    from <- at
  }
  to <- last[first <= end & last >= end]
  if (!same(end:to, end)) {
    to <- end
  }
  new <- paste0(
    substr(p$text, from, at - 1L),
    replace,
    substr(p$text, end + 1L, to)
  )
  old_words <- split_words(substr(p$text, from, to))
  new_words <- split_words(new)
  fit <- common_ends(old_words, new_words)
  if (fits_two_places(old_words, new_words, context[from:to])) {
    return(list(problem = two_places))
  }
  size <- function(x) return(sum(nchar(x)))
  keep <- seq_len(length(new_words) - fit$start - fit$end) + fit$start
  return(list(
    from = from + size(utils::head(old_words, fit$start)),
    to = to - size(utils::tail(old_words, fit$end)),
    new = paste(new_words[keep], collapse = "")
  ))
}

two_places <- paste0(
  "the change fits two places with different formats or tracked changes. Give a `find` that ",
  "starts or ends at the text to change."
)

split_words <- function(x) {
  return(regmatches(x, gregexpr(word_pattern, x, perl = TRUE))[[1]])
}

# The number of elements that are the same at the start of the vectors `a` and `b`.
common_start <- function(a, b) {
  n <- min(length(a), length(b))
  same <- a[seq_len(n)] == b[seq_len(n)]
  return(sum(cumprod(same)))
}

# The number of elements that `old` and `new` share at the start and then at the end, as
# `start` and `end`. No element counts twice.
common_ends <- function(old, new) {
  start <- common_start(old, new)
  rest <- min(length(old), length(new)) - start
  return(list(
    start = start,
    end = min(rest, common_start(rev(old), rev(new)))
  ))
}

# TRUE when the text that stays of `old` is not the same for a reader if one looks for the
# common end first. So the change fits "very very good" and "very good" twice when only one
# "very" is bold. `context` is that of each character of `old`.
fits_two_places <- function(old, new, context) {
  first <- common_ends(old, new)
  last <- common_ends(rev(old), rev(new))
  word <- rep(seq_along(old), nchar(old))
  kept <- function(start, end) {
    return(context[word <= start | word > length(old) - end])
  }
  return(!identical(kept(first$start, first$end), kept(last$end, last$start)))
}

# The place of the new text `new` after the character `left` of `p`, as plan_change() gives
# it, or a list with `label`. A new sentence goes after the footnote mark of the one before.
insertion_place <- function(p, left, new) {
  right <- left + 1L
  before <- place_beside(p, left)
  after <- place_beside(p, right)
  if (before$free && !is_after_mark(p, before$leaf, after$leaf, new)) {
    return(list(side = "after", char = left))
  }
  if (after$free) {
    return(list(side = "before", char = right))
  }
  if (after$there) {
    return(list(label = p$leaves$label[after$leaf]))
  }
  # The end of the paragraph is in a field that goes on, or in a content control
  # around the paragraph.
  if (length(p$field$open) > 0) {
    return(list(label = closed_elements[["fldSimple"]]))
  }
  if (!is_absent(xml2::xml_find_first(p$node, "ancestor::w:sdt", p$ns))) {
    return(list(label = closed_elements[["sdt"]]))
  }
  return(list(side = "end", char = NA_integer_))
}

# The character `char` of `p`, which can be one beyond an end: `there`, `leaf` and
# `free`, TRUE when new text can stand beside it.
place_beside <- function(p, char) {
  there <- char >= 1 && char <= length(p$chars)
  beyond <- if (char < 1) 0L else nrow(p$leaves) + 1L
  leaf <- if (there) p$chars[char] else beyond
  free <- there && is.na(p$leaves$closed[leaf])
  return(list(there = there, leaf = leaf, free = free))
}

# TRUE when the new text `new` starts a new part of the text after the leaf `left` of `p`, and
# a footnote mark or a picture stands before the leaf `right`.
is_after_mark <- function(p, left, right, new) {
  at <- seq_len(nrow(p$leaves))
  is_mark <- p$leaves$kind == "object" & is.na(p$leaves$closed)
  return(
    any(is_mark & at > left & at < right) &&
      grepl("^\\s", new) &&
      grepl("[.,;:!?)]$", p$leaves$text[left])
  )
}

# `change` of `p` with `model`, the character whose format each character of its new text takes,
# or a list with `problem`. A character that stays the same at the start or at the end of a
# changed word keeps its format. The others take the one format of the text that they replace,
# or else that of the text beside them.
with_model <- function(p, change) {
  gone <- seq_len(change$to - change$from + 1L) + change$from - 1L
  old <- strsplit(substr(p$text, change$from, change$to), "")[[1]]
  new <- strsplit(change$new, "")[[1]]
  fit <- common_ends(old, new)
  if (fits_two_places(old, new, p$context$all[gone])) {
    return(list(problem = two_places))
  }
  middle <- seq_len(length(new) - fit$start - fit$end) + fit$start
  replaced <- gone[seq_len(length(old) - fit$start - fit$end) + fit$start]
  model <- integer(length(new))
  model[seq_len(fit$start)] <- utils::head(gone, fit$start)
  model[seq_len(fit$end) + length(new) - fit$end] <- utils::tail(gone, fit$end)
  if (length(middle) > 0 && length(replaced) > 0) {
    if (length(unique(p$context$format[replaced])) > 1) {
      return(list(
        problem = paste0(
          "the replaced text has more than one format, such as plain and superscript. Give ",
          "an item for the text in each format."
        )
      ))
    }
    model[middle] <- replaced[1]
  } else if (length(middle) > 0) {
    beside <- beside_char(p, change, fit$start, new[middle])
    if (is.null(beside)) {
      return(list(
        problem = paste0(
          "the new text stands directly beside superscript or subscript text, so its format ",
          "is not clear. Edit it in Word."
        )
      ))
    }
    model[middle] <- beside
  }
  change$model <- model
  return(change)
}

# The character of `p` whose format the inserted signs `new` of `change` take: the one before
# them, or the one after them at the start of a paragraph or after a closed element. After
# superscript or subscript, a space or a sign of punctuation takes the nearest other format. A
# letter or a number directly before or after a script can belong to it or not, so the result is
# NULL. NA when the paragraph has no text with a format to take. `start` is the number of
# characters that stay at the start of the changed word.
beside_char <- function(p, change, start, new) {
  is_free <- is.na(p$leaves$closed[p$chars])
  is_text <- function(sign) return(grepl("[\\p{L}\\p{N}]", sign, perl = TRUE))
  left <- change$from + start - 1L
  right <- left + 1L
  scripts <- which(is_free & p$context$script)
  after_script <- left %in% scripts && is_text(new[1])
  if (after_script || (right %in% scripts && is_text(new[length(new)]))) {
    return(NULL)
  }
  usable <- which(is_free & !p$context$script)
  for (char in c(left, if (!left %in% scripts) right)) {
    if (char %in% usable) {
      return(char)
    }
  }
  return(usable[order(abs(usable - left), usable)][1])
}
