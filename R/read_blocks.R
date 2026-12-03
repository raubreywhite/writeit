#' Read the blocks file
#'
#' `read_blocks()` reads the values that [write_blocks()] wrote. In a knitr
#' document, fake values put the mark `**FAKE DATA**` at the top of the
#' output.
#'
#' @param path The path of the blocks file.
#' @param fake_attribute The name of the attribute that marks fake values.
#'   The values are fake when this attribute of the list is `TRUE`.
#' @details
#' When the values are fake and knitr renders a document,
#' `read_blocks()` adds a knitr document hook. The hook puts
#' `**FAKE DATA**` at the top of the output, after the YAML header when the
#' output starts with one. It keeps the document hook that was there.
#'
#' The knitr option `paste0(fake_attribute, "_marked")` records the hook, so
#' a document gets the mark once, however many reads it does. knitr sets its
#' options and hooks back at the end of each document. Outside knitr, and on
#' values that are not fake, `read_blocks()` only reads.
#' @return The values: the list that [write_blocks()] wrote, with its
#'   attributes.
#' @examples
#' path <- tempfile(fileext = ".qs2")
#' write_blocks(list(estimates = data.frame(term = "x", estimate = 1.2)), path)
#' read_blocks(path)
#' unlink(path)
#' @family blocks
#' @export
read_blocks <- function(path, fake_attribute = "writeit_fake") {
  values <- qs2::qs_read(path)
  if (isTRUE(attr(values, fake_attribute))) {
    mark_fake_document(paste0(fake_attribute, "_marked"))
  }
  return(values)
}

# The text at the top of a knitr document that reads fake values.
fake_document_label <- "**FAKE DATA**"

# During knitr::knit(), adds a document hook that puts fake_document_label
# at the top of the output, after a YAML header. The knitr option `marked`
# records the hook, so it adds the hook once for each document. It keeps the
# document hook that was there. Outside knitr it does nothing.
mark_fake_document <- function(marked) {
  if (!isTRUE(getOption("knitr.in.progress"))) {
    return(invisible(NULL))
  }
  if (isTRUE(knitr::opts_knit$get(marked))) {
    return(invisible(NULL))
  }
  knitr::opts_knit$set(structure(list(TRUE), names = marked))
  old <- knitr::knit_hooks$get("document")
  knitr::knit_hooks$set(document = function(x) {
    if (is.function(old)) {
      x <- old(x)
    }
    return(add_fake_label(x))
  })
  return(invisible(NULL))
}

# The output `x` of a knitr document with fake_document_label at its top,
# after the YAML header when the output starts with one.
add_fake_label <- function(x) {
  text <- paste(x, collapse = "\n")
  yaml <- regmatches(
    text,
    regexpr("^---\\n(?s).*?\\n---\\n", text, perl = TRUE)
  )
  rest <- substring(text, nchar(paste(yaml, collapse = "")) + 1)
  return(paste0(
    paste(yaml, collapse = ""),
    "\n",
    fake_document_label,
    "\n\n",
    rest
  ))
}
