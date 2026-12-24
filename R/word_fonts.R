# The fonts of a .docx, and those that LibreOffice used in their place.

# The groups of fonts with the same widths. A line breaks at the same place in each of them.
same_widths <- list(
  c(
    "arial",
    "helvetica",
    "liberationsans",
    "arimo",
    "nimbussans",
    "nimbussansl",
    "texgyreheros"
  ),
  c(
    "timesnewroman",
    "times",
    "liberationserif",
    "tinos",
    "nimbusroman",
    "nimbusromanno9l",
    "texgyretermes"
  ),
  c(
    "couriernew",
    "courier",
    "liberationmono",
    "cousine",
    "nimbusmono",
    "nimbusmonol",
    "texgyrecursor"
  ),
  c("calibri", "carlito"),
  c("cambria", "caladea")
)

# What LibreOffice did with each font `wanted` of the document, when the PDF has the fonts
# `given`: a data.frame with `font`, `state` and `by`, the name of the font in its place.
# `state` is "here", "same" for a font with the same widths, or "other", which can move a line.
# When a font of the PDF is also one of the document, or came for a font of the same widths, it
# can be the one in the place of another too. `by` then starts with "?", and holds each font of
# the PDF.
font_states <- function(wanted, given) {
  forms <- lapply(given, font_forms)
  has <- function(keys) {
    return(vapply(forms, function(f) return(any(f %in% keys)), logical(1)))
  }
  group <- function(key) {
    return(unlist(Filter(function(g) return(key %in% g), same_widths)))
  }
  key <- font_key(wanted)
  equal <- vapply(key, function(k) return(any(has(group(k)))), logical(1))
  state <- ifelse(
    key %in% unlist(forms),
    "here",
    ifelse(equal, "same", "other")
  )
  other <- if (all(state == "other")) {
    paste(given, collapse = " and ")
  } else {
    paste0("?", paste(given, collapse = " or "))
  }
  by <- vapply(
    seq_along(key),
    function(i) {
      return(switch(
        state[i],
        here = "",
        same = given[has(group(key[i]))][1],
        other
      ))
    },
    character(1)
  )
  return(data.frame(
    font = as.character(wanted),
    state = as.character(state),
    by = by
  ))
}

# What a message says on the fonts `fonts` of the document. `states` is the value of
# font_states(). "" when LibreOffice used each of them.
font_note <- function(fonts, states) {
  gone <- states[states$font %in% fonts & states$state != "here", ]
  if (nrow(gone) == 0) {
    return("")
  }
  parts <- lapply(split(gone, factor(gone$by, unique(gone$by))), function(x) {
    font <- paste(x$font, collapse = " and ")
    if (startsWith(x$by[1], "?")) {
      by <- substring(x$by[1], 2)
      return(paste0("another font in place of ", font, ", probably with ", by))
    }
    return(paste0(
      x$by[1],
      " in place of ",
      font,
      if (x$state[1] == "same") ", with the same widths"
    ))
  })
  return(paste("LibreOffice used", paste(unlist(parts), collapse = "; ")))
}

# The names `x` of fonts in one form.
font_key <- function(x) {
  return(gsub("[^a-z0-9]", "", tolower(x)))
}

# The forms of the name `x` of a font in a PDF, such as "Arial-BoldMT" and "TimesNewRomanPSMT":
# with and without what comes after the hyphen.
font_forms <- function(x) {
  whole <- font_key(x)
  family <- font_key(sub("[-,].*$", "", x))
  return(unique(sub("(ps)?(mt)?$", "", c(whole, family))))
}

# The names of the fonts of the PDF `pdf`, without the prefix of an embedded part. `words` is
# the number of its words. Stops when there are words and no font.
pdf_fonts <- function(pdf, folder, words, seconds) {
  file <- file.path(folder, "fonts.txt")
  run_program("pdffonts", shQuote(pdf), seconds, file)
  lines <- readLines(file, warn = FALSE)
  if (length(lines) < 2 || (words > 0 && length(lines) < 3)) {
    stop("pdffonts gave no font", call. = FALSE)
  }
  names <- sub(" .*$", "", lines[-(1:2)])
  names <- sub("^[A-Z]{6}\\+", "", names)
  return(unique(sub("[-,].*$", "", names)))
}

# The fonts of the text of `docx`, a value of read_docx(): a data.frame with one row for each
# run with text, and
# - `id`: the number of its paragraph, in the order of the body.
# - `font`: that of the run, else that of its styles or of the styles below them, and else that
#   of the defaults.
# - `size`: the number of its characters.
# - `heading`: TRUE in a heading or a title.
docx_fonts <- function(docx) {
  styles <- docx$styles
  theme <- theme_fonts(docx$parts)
  font_of <- function(nodes, path) {
    fonts <- xml2::xml_find_first(nodes, paste0(path, "w:rFonts"))
    own <- xml2::xml_attr(fonts, "ascii")
    kind <- substr(xml2::xml_attr(fonts, "asciiTheme"), 1, 5)
    return(ifelse(is.na(kind), own, unname(theme[kind])))
  }
  nodes <- xml2::xml_find_all(styles, "//w:style")
  by_style <- inherited(font_of(nodes, "w:rPr/"), nodes)
  paragraphs <- number_paragraphs(docx$body)
  runs <- xml2::xml_find_all(paragraphs, ".//w:r[w:t[normalize-space()]]")
  attribute <- function(path, name = "val") {
    return(xml2::xml_attr(xml2::xml_find_first(runs, path), name))
  }
  normal <- xml2::xml_attr(
    xml2::xml_find_first(
      styles,
      "//w:style[@w:type='paragraph'][@w:default='1' or @w:default='true']"
    ),
    "styleId"
  )
  style <- attribute("ancestor::w:p[1]/w:pPr/w:pStyle")
  style[is.na(style)] <- normal
  table <- attribute("ancestor::w:tbl[1]/w:tblPr/w:tblStyle")
  font <- font_of(runs, "w:rPr/")
  defaults <- font_of(
    xml2::xml_root(styles),
    "w:docDefaults/w:rPrDefault/w:rPr/"
  )
  for (other in list(
    by_style[attribute("w:rPr/w:rStyle")],
    by_style[style],
    by_style[table],
    defaults
  )) {
    font <- ifelse(is.na(font), unname(other), font)
  }
  name <- xml2::xml_attr(xml2::xml_find_first(nodes, "w:name"), "val")
  name <- name[match(style, xml2::xml_attr(nodes, "styleId"))]
  out <- data.frame(
    id = as.integer(attribute("ancestor::w:p[1]", paragraph_number)),
    font = as.character(font),
    size = nchar(xml2::xml_text(runs)),
    heading = grepl("^(heading[0-9]*|title|subtitle)$", style_key(name))
  )
  return(out[!is.na(out$font) & nzchar(out$font), ])
}

# The fonts of the theme of the .docx with the parts `parts`, with the names "minor" and
# "major".
theme_fonts <- function(parts) {
  file <- related_parts(parts, "theme")
  if (length(file) == 0) {
    return(c(minor = NA_character_, major = NA_character_))
  }
  theme <- xml2::read_xml(parts[[file[1]]])
  face <- function(kind) {
    return(xml2::xml_attr(
      xml2::xml_find_first(
        theme,
        paste0("//*[local-name()='", kind, "Font']/*[local-name()='latin']")
      ),
      "typeface"
    ))
  }
  return(c(minor = face("minor"), major = face("major")))
}
