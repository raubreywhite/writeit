# The forms of a .docx that more than one step reads: the relationships of its parts and its
# switches. Word and other programs write more forms than Pandoc does, and a header or a footer
# of reference.docx goes into the file as it is.

word_relations <- "word/_rels/document.xml.rels"
office_types <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
package_types <- "http://schemas.openxmlformats.org/package/2006/"

# The two names of the namespace of Word: that of each program, and that of the strict form.
word_spaces <- c(
  "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
  "http://purl.oclc.org/ooxml/wordprocessingml/main"
)

# The part `part` with the bytes `x`, as XML. Each path of this package has the prefix w, which
# Word, LibreOffice and Pandoc write. With another prefix, no path finds a thing, so it stops.
read_word_part <- function(x, part) {
  node <- xml2::read_xml(x)
  ns <- xml2::xml_ns(node)
  other <- names(ns)[ns %in% word_spaces]
  if (length(other) > 0 && !"w" %in% other) {
    stop(
      "The part ",
      part,
      " of reference.docx has another prefix than w for the elements of Word. ",
      "Open reference.docx in Word, and save it.",
      call. = FALSE
    )
  }
  return(node)
}

# The relationships of word/document.xml in the bytes or the file `x`: a data.frame with `id`,
# `kind`, such as "footer", and `part`, the name in `names` of the part that it points to, or
# NA. The kind says what a part is, because a footer can have any name. A target is relative to
# word/, or starts at the top with a slash. The names of parts have no case.
relations <- function(x, names) {
  links <- if (!is.null(x)) xml2::xml_children(xml2::read_xml(x))
  attribute <- function(name) {
    return(as.character(if (!is.null(links)) xml2::xml_attr(links, name)))
  }
  target <- attribute("Target")
  target <- ifelse(
    startsWith(target, "/"),
    substring(target, 2),
    paste0("word/", sub("^[.]/", "", target))
  )
  target <- sub("^word/[.][.]/", "", target)
  return(data.frame(
    id = attribute("Id"),
    kind = basename(attribute("Type")),
    part = as.character(names)[match(tolower(target), tolower(names))]
  ))
}

# The names of the parts of `parts` of the kinds `kinds`, such as "header" and "comments".
related_parts <- function(parts, kinds) {
  links <- relations(parts[[word_relations]], names(parts))
  found <- links$part[links$kind %in% kinds]
  return(unique(found[!is.na(found)]))
}

# TRUE for each element of `elements` that is a switch of Word and is on: without a value, or
# with another one than "0", "false" and "off". Each reader of a switch goes through here.
switched_on <- function(elements) {
  value <- xml2::xml_attr(elements, "val", default = "true")
  return(!is.na(xml2::xml_name(elements)) & !value %in% c("0", "false", "off"))
}

# TRUE when `node` has a switch at `path` that is on.
is_on <- function(node, path) {
  return(any(switched_on(xml2::xml_find_all(node, path))))
}
