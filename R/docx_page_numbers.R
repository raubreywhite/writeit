# The page numbers of a rendered .docx for finish_docx(). Each page has one, unless
# reference.docx has a field PAGE in a header or a footer already.

word_relations <- "word/_rels/document.xml.rels"
office_types <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
package_types <- "http://schemas.openxmlformats.org/package/2006/"

# The attributes of the root of a footer part, which declare its prefixes.
footer_root <- paste0(
  "<w:ftr xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" ",
  "xmlns:r=\"",
  office_types,
  "\">"
)

# The parts `parts` of a .docx with a page number on each page. `body` is the body of
# word/document.xml, which changes in place, after share_headers(). Without a field PAGE in a
# header or a footer that a section uses, each footer that is there gets the number below its
# text, and each section without a footer gets a new one. The sections share it, and each kind
# of page has a part of its own, so a change of the first page changes no other one. The
# numbers then run from 1.
number_pages <- function(parts, body) {
  sections <- section_nodes(body)
  used <- used_parts(parts, sections)
  there <- unique(used$part[!is.na(used$part)])
  if (any(vapply(parts[there], has_page_field, logical(1)))) {
    return(parts)
  }
  is_footer <- used$place == "footer"
  for (part in intersect(there, used$part[is_footer])) {
    footer <- xml2::read_xml(parts[[part]])
    number <- xml2::read_xml(paste0(footer_root, page_number, "</w:ftr>"))
    xml2::xml_add_child(footer, xml2::xml_child(number))
    parts[[part]] <- xml_bytes(footer)
  }
  lacks <- used[is_footer & is.na(used$part), ]
  root <- xml2::xml_root(body)
  # A second declaration of the prefix would take the images of the file away.
  if (nrow(lacks) > 0 && !"r" %in% names(xml2::xml_ns(root))) {
    xml2::xml_set_attr(root, "xmlns:r", office_types)
  }
  for (type in unique(lacks$type)) {
    got <- add_footer(parts)
    parts <- got$parts
    for (section in sections[lacks$section[lacks$type == type]]) {
      add_after(
        section,
        "w:footerReference",
        c("headerReference", "footerReference"),
        "w:type" = type,
        "r:id" = got$id
      )
    }
  }
  for (numbers in xml2::xml_find_all(sections, "w:pgNumType[@w:start]")) {
    without_start(numbers)
  }
  return(parts)
}

# The paragraph with the page number: the field PAGE as Word writes it, centred, at 9 pt and
# with single spacing. It has no line number.
page_number <- local({
  size <- "<w:rPr><w:sz w:val=\"18\"/><w:szCs w:val=\"18\"/></w:rPr>"
  sign <- function(type) {
    return(paste0("<w:fldChar w:fldCharType=\"", type, "\"/>"))
  }
  runs <- c(
    sign("begin"),
    "<w:instrText xml:space=\"preserve\"> PAGE </w:instrText>",
    sign("separate"),
    "<w:t>1</w:t>",
    sign("end")
  )
  paste0(
    "<w:p><w:pPr><w:suppressLineNumbers/>",
    "<w:spacing w:before=\"0\" w:after=\"0\" w:line=\"240\" w:lineRule=\"auto\"/>",
    "<w:ind w:left=\"0\" w:right=\"0\" w:firstLine=\"0\"/><w:jc w:val=\"center\"/>",
    size,
    "</w:pPr>",
    paste0("<w:r>", size, runs, "</w:r>", collapse = ""),
    "</w:p>"
  )
})

# The header and the footer of each kind of page of each section: a data.frame with `section`,
# the number of the section, `place`, "header" or "footer", `type`, and `part`, NA for none. A
# section without one of its own has that of the section before it. The type "first" counts
# with w:titlePg only, and "even" with w:evenAndOddHeaders only.
used_parts <- function(parts, sections) {
  settings <- parts[["word/settings.xml"]]
  even <- !is.null(settings) &&
    is_on(xml2::read_xml(settings), "w:evenAndOddHeaders")
  targets <- relation_targets(parts)
  rows <- expand.grid(
    type = c("default", "first", "even"),
    place = c("header", "footer"),
    stringsAsFactors = FALSE
  )
  part <- rep(NA_character_, nrow(rows))
  out <- list()
  for (i in seq_along(sections)) {
    path <- paste0(
      "w:",
      rows$place,
      "Reference[@w:type='",
      rows$type,
      "']/@r:id"
    )
    id <- vapply(
      path,
      function(p) return(reference_id(sections[[i]], p)),
      character(1)
    )
    own <- unname(targets[id])
    part[!is.na(own)] <- own[!is.na(own)]
    kinds <- c(
      "default",
      if (is_on(sections[[i]], "w:titlePg")) "first",
      if (even) "even"
    )
    out[[i]] <- cbind(section = i, rows, part = part)[rows$type %in% kinds, ]
  }
  return(do.call(rbind, out))
}

# The id at `path` in the section `section`, or NA. A document without a reference MAY not
# declare the prefix r.
reference_id <- function(section, path) {
  ns <- c(xml2::xml_ns(section), r = office_types)
  ns <- ns[!duplicated(names(ns))]
  return(xml2::xml_text(xml2::xml_find_first(section, path, ns)))
}

# TRUE when `node` has the element `tag` of a property that is on or off, and it is on.
is_on <- function(node, tag) {
  found <- xml2::xml_find_first(node, tag)
  value <- xml2::xml_attr(found, "val", default = "true")
  return(!is_absent(found) && !value %in% c("0", "false", "off"))
}

# The parts of `parts` that word/document.xml points to, named by the id of the relationship.
relation_targets <- function(parts) {
  if (is.null(parts[[word_relations]])) {
    return(character(0))
  }
  links <- xml2::xml_children(xml2::read_xml(parts[[word_relations]]))
  target <- xml2::xml_attr(links, "Target")
  target <- ifelse(
    startsWith(target, "/"),
    substring(target, 2),
    paste0("word/", target)
  )
  target[!target %in% names(parts)] <- NA
  return(stats::setNames(target, xml2::xml_attr(links, "Id")))
}

# TRUE when the part with the bytes `part` has a field PAGE, which can stand in more than one
# run. PAGEREF and NUMPAGES are other fields.
has_page_field <- function(part) {
  node <- xml2::read_xml(part)
  simple <- xml2::xml_attr(xml2::xml_find_all(node, ".//w:fldSimple"), "instr")
  code <- vapply(field_codes(node), field_text, character(1))
  is_page <- grepl("(?i)^\\s*PAGE(?![A-Z])", c(simple, code), perl = TRUE)
  return(any(is_page) || length(xml2::xml_find_all(node, ".//w:pgNum")) > 0)
}

# The parts `parts` with a new footer that has the page number, its relationship and its
# content type: a list with `parts` and `id`, that of the relationship.
add_footer <- function(parts) {
  free <- function(pattern, taken) {
    names <- sprintf(pattern, seq_len(length(taken) + 1))
    return(names[!tolower(names) %in% tolower(taken)][1])
  }
  part <- free("word/footer%d.xml", names(parts))
  head <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n"
  parts[[part]] <- charToRaw(paste0(head, footer_root, page_number, "</w:ftr>"))
  if (is.null(parts[[word_relations]])) {
    parts[[word_relations]] <- charToRaw(paste0(
      head,
      "<Relationships xmlns=\"",
      package_types,
      "relationships\"/>"
    ))
  }
  links <- xml2::read_xml(parts[[word_relations]])
  id <- free("rId%d", xml2::xml_attr(xml2::xml_children(links), "Id"))
  xml2::xml_add_child(
    links,
    "Relationship",
    Id = id,
    Type = paste0(office_types, "/footer"),
    Target = basename(part)
  )
  parts[[word_relations]] <- xml_bytes(links)
  types <- xml2::read_xml(parts[["[Content_Types].xml"]])
  xml2::xml_add_child(
    types,
    "Override",
    PartName = paste0("/", part),
    ContentType = paste0(
      "application/vnd.openxmlformats-officedocument.",
      "wordprocessingml.footer+xml"
    )
  )
  parts[["[Content_Types].xml"]] <- xml_bytes(types)
  return(list(parts = parts, id = id))
}
