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
# `file` is the file in the message.
read_word_part <- function(x, part, file = "reference.docx") {
  node <- xml2::read_xml(x)
  ns <- xml2::xml_ns(node)
  other <- names(ns)[ns %in% word_spaces]
  if (length(other) > 0 && !"w" %in% other) {
    stop(
      "The part ",
      part,
      " of ",
      file,
      " has another prefix than w for the elements of Word. ",
      "Open ",
      file,
      " in Word, and save it.",
      call. = FALSE
    )
  }
  return(node)
}

# The text `x` with each percent code as its character, such as "%20". The codes of a slash and
# of a backslash stay, because such a sign is no end of a folder.
decoded <- function(x) {
  codes <- gregexpr("(?:%(?!2F|5C)[0-9A-Fa-f]{2})+", x, TRUE, perl = TRUE)
  regmatches(x, codes) <- lapply(regmatches(x, codes), function(found) {
    return(vapply(found, utils::URLdecode, character(1)))
  })
  Encoding(x) <- "UTF-8"
  # A code that is no text of UTF-8 names no part.
  return(ifelse(validUTF8(x), x, NA_character_))
}

# The part that each target of `target` points to, from a part in the folder `folder`, as a
# path from the top of the file without a slash in front. NA when it points to no part. The
# steps are those of RFC 3986, and two slashes count as one, as on a disk:
# - what stands after "#" or "?" is no part of the path.
# - a path with a slash in front starts at the top, and each other one in `folder`.
# - "." is the same folder and ".." the one above it. Above the top there is only the top.
# - a path that ends with a slash, "." or ".." is a folder.
resolved_target <- function(target, folder = "word") {
  one <- function(path) {
    if (is.na(path)) {
      return(NA_character_)
    }
    path <- decoded(sub("[?#].*$", "", trimws(path)))
    if (
      is.na(path) || grepl("^$|(^|/)[.]{0,2}$|^[A-Za-z][A-Za-z0-9+.-]*:", path)
    ) {
      return(NA_character_)
    }
    if (!startsWith(path, "/")) {
      path <- paste0(folder, "/", path)
    }
    out <- character(0)
    for (step in strsplit(path, "/+")[[1]]) {
      if (step == "..") {
        out <- utils::head(out, -1)
      } else if (!step %in% c("", ".")) {
        out <- c(out, step)
      }
    }
    return(paste(out, collapse = "/"))
  }
  return(vapply(as.character(target), one, character(1), USE.NAMES = FALSE))
}

# The relationships in the bytes or the file `x`, of a part in the folder `folder`: a
# data.frame with `id`, `kind`, such as "footer", and `part`, the name in `names` of the part
# that it points to, or NA. The kind says what a part is, because a footer can have any name.
# The names of parts have no case. They MAY have a percent code too. A relationship with the
# mode External points outside the file.
relations <- function(x, names, folder = "word") {
  links <- if (!is.null(x)) xml2::xml_children(xml2::read_xml(x))
  attribute <- function(name) {
    return(as.character(if (!is.null(links)) xml2::xml_attr(links, name)))
  }
  target <- resolved_target(attribute("Target"), folder)
  target[tolower(attribute("TargetMode")) %in% "external"] <- NA
  names <- as.character(names)
  at <- match(tolower(target), tolower(decoded(names)), incomparables = NA)
  return(data.frame(
    id = attribute("Id"),
    kind = basename(attribute("Type")),
    part = names[at]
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

# The parts `parts` with the new part `x`, its relationship from word/document.xml and its
# content type: a list with `parts`, `part`, its name, and `id`, that of the relationship.
# `x` is the text of the part without the XML declaration. `pattern` is its name, with "%s"
# for the number that makes it a new one, and `first` is tried before the numbers.
add_word_part <- function(parts, pattern, x, type, content_type, first = NULL) {
  free <- function(pattern, taken, first = NULL) {
    names <- sprintf(pattern, c(first, seq_len(length(taken) + 1)))
    return(names[!tolower(names) %in% tolower(taken)][1])
  }
  part <- free(pattern, names(parts), first)
  head <- "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n"
  parts[[part]] <- charToRaw(enc2utf8(paste0(head, x)))
  if (is.null(parts[[word_relations]])) {
    parts[[word_relations]] <- charToRaw(paste0(
      head,
      "<Relationships xmlns=\"",
      package_types,
      "relationships\"/>"
    ))
  }
  links <- xml2::read_xml(parts[[word_relations]])
  id <- free("rId%s", xml2::xml_attr(xml2::xml_children(links), "Id"))
  xml2::xml_add_child(
    links,
    "Relationship",
    Id = id,
    Type = type,
    Target = basename(part)
  )
  parts[[word_relations]] <- xml_bytes(links)
  types <- xml2::read_xml(parts[["[Content_Types].xml"]])
  xml2::xml_add_child(
    types,
    "Override",
    PartName = paste0("/", part),
    ContentType = paste0(
      "application/vnd.openxmlformats-officedocument.wordprocessingml.",
      content_type
    )
  )
  parts[["[Content_Types].xml"]] <- xml_bytes(types)
  return(list(parts = parts, part = part, id = id))
}
