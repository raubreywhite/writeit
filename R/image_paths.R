# The rule image_paths: each image of a draft is a copy of a file of the output
# folder. The rule reads what the render wrote, and not the code of the .qmd file, so
# it does not matter how the .qmd file names an image. draft_current fails a draft
# whose render is older than its .qmd file.

# For each .qmd file at the top of resources/ of the newest draft:
# - each picture of its .docx file has the path ../<name>, where <name> is a file at
#   the top of the draft, and holds the bytes of that file. Pandoc writes the path
#   beside each picture, and hide_picture_path() leaves its name and a mark for "../".
# - each image of its .md file has such a path. So an absent image, which Pandoc leaves
#   out of the .docx file, fails too.
#
# One FAIL row for each path, and one for a .qmd file without its .docx or .md file.
# One SKIP row when there is no draft or no .qmd file.
rule_image_paths <- function(
  path,
  files,
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  draft <- newest_draft(path, drafts, draft_pattern)$folder
  if (is.null(draft)) {
    return(image_row("", "there is no draft", "SKIP"))
  }
  built <- file.path(path, draft)
  qmd <- qmd_files(file.path(built, built_resources))
  if (length(qmd) == 0) {
    detail <- paste0(draft, " has no .qmd file in ", built_resources, "/")
    return(image_row("", detail, "SKIP"))
  }
  rows <- lapply(qmd, function(f) {
    faults <- image_faults(built, sub("\\.qmd$", "", f, ignore.case = TRUE))
    file <- rep(
      paste0(draft, "/", built_resources, "/", f),
      length(faults)
    )
    return(image_row(file, paste0(file, ": ", faults, recycle0 = TRUE)))
  })
  return(do.call(rbind, rows))
}

# The rows of image_paths with the status `status`.
image_row <- function(path, detail, status = "FAIL") {
  return(handover_row("image_paths", status, path, detail))
}

# The faults of image_paths for the source <stem>.qmd of the draft folder `built`.
image_faults <- function(built, stem) {
  docx <- file.path(built, paste0(stem, ".docx"))
  md <- file.path(built, built_resources, paste0(stem, ".md"))
  absent <- !utils::file_test("-f", c(docx, md))
  if (any(absent)) {
    return(paste0(
      "there is no rendered ",
      basename(c(docx, md)[absent][1]),
      ", so nothing shows its images"
    ))
  }
  pictures <- tryCatch(docx_pictures(docx), error = function(e) return(NULL))
  if (is.null(pictures)) {
    return(paste0("R cannot read the pictures of ", basename(docx)))
  }
  top <- top_files(built)
  paths <- unique(c(pictures$path, md_images(md)))
  other <- paths[!paths %in% paste0("../", top, recycle0 = TRUE)]
  at_top <- pictures[!pictures$path %in% other, , drop = FALSE]
  now <- unname(tools::md5sum(file.path(built, sub("^../", "", at_top$path))))
  same <- vapply(
    seq_along(now),
    function(i) return(now[i] %in% at_top$md5[[i]]),
    logical(1)
  )
  return(c(
    paste0(
      "the image ",
      encodeString(other, quote = "\""),
      " is not a file at the top of the draft. Write ../<name>, with the name of ",
      "a file of the output folder",
      recycle0 = TRUE
    ),
    paste0(
      basename(docx),
      " holds another image than ",
      unique(at_top$path[!same]),
      " is now",
      recycle0 = TRUE
    )
  ))
}

# The pictures of the .docx file `file`: a data.frame with `path`, the path that
# Pandoc writes in the element pic:cNvPr, and `md5`, a list with the md5 of each
# image that the picture embeds. An SVG can have a PNG beside it. The headers and the
# footers come from reference.docx, so they do not count.
docx_pictures <- function(file) {
  dir <- tempfile("writeit_docx")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  # A file that is no zip file gives a warning, and then has no document.xml.
  suppressWarnings(utils::unzip(file, exdir = dir))
  word <- file.path(dir, "word")
  if (!file.exists(file.path(word, "document.xml"))) {
    stop(file, " is not a .docx file with word/document.xml.", call. = FALSE)
  }
  parts <- list.files(word, pattern = "\\.xml$")
  file <- file.path(dir, word_relations)
  links <- relations(if (file.exists(file)) file, paste0("word/", parts))
  parts <- setdiff(
    parts,
    basename(links$part[links$kind %in% c("header", "footer")])
  )
  found <- lapply(parts, function(p) return(part_pictures(word, p)))
  none <- data.frame(path = character(0), md5 = I(list()))
  return(do.call(rbind, c(list(none), found)))
}

# The pictures of the part `part` of the folder `word`, as docx_pictures() gives
# them, or NULL without one. A picture without a path has the path "".
part_pictures <- function(word, part) {
  pictures <- xml2::xml_find_all(
    xml2::read_xml(file.path(word, part)),
    "//*[local-name()='pic']"
  )
  if (length(pictures) == 0) {
    return(NULL)
  }
  media <- part_media(word, part)
  path <- vapply(
    pictures,
    function(p) {
      place <- xml2::xml_find_first(p, ".//*[local-name()='cNvPr']")
      path <- xml2::xml_attr(place, "descr", default = "")
      ours <- identical(xml2::xml_attr(place, "name"), draft_image)
      return(if (ours) paste0("../", path) else path)
    },
    character(1)
  )
  md5 <- lapply(pictures, function(p) {
    ids <- xml2::xml_find_all(p, ".//@*[local-name()='embed']")
    return(unname(media[xml2::xml_text(ids)]))
  })
  return(data.frame(path = path, md5 = I(md5)))
}

# The md5 of the target of each relationship of the part `part` of the folder `word`,
# named by its id. NA for a target that is no file there.
part_media <- function(word, part) {
  rels <- file.path(word, "_rels", paste0(part, ".rels"))
  if (!file.exists(rels)) {
    return(character(0))
  }
  nodes <- xml2::xml_children(xml2::read_xml(rels))
  target <- file.path(word, xml2::xml_attr(nodes, "Target"))
  return(stats::setNames(
    unname(tools::md5sum(target)),
    xml2::xml_attr(nodes, "Id")
  ))
}

# The paths of the images of the .md file `file` that Pandoc wrote: ![text](path),
# with each bracket of the text after a backslash or in a pair, and <img src="path">.
# A sign ! after a backslash starts no image.
# The code blocks do not count.
md_images <- function(file) {
  text <- readLines(file, warn = FALSE, encoding = "UTF-8")
  fence <- grepl("^ {0,3}(```|~~~)", text)
  text <- paste(text[cumsum(fence) %% 2 == 0 & !fence], collapse = "\n")
  label <- "(?<!\\\\)!(\\[(?:\\\\.|[^\\]\\[\\\\]|(?1))*+\\])"
  patterns <- c(
    paste0("(?s)", label, "\\(\\s*<([^>]*)>.*"),
    paste0("(?s)", label, "\\(\\s*([^<\\s)][^\\s)]*).*"),
    "(?s)(<img)\\s[^>]*?src\\s*=\\s*[\"']([^\"']*)[\"'].*"
  )
  found <- lapply(patterns, function(p) {
    start <- sub("\\.\\*$", "", p)
    hits <- regmatches(text, gregexpr(start, text, perl = TRUE))[[1]]
    return(sub(paste0("^", p, "$"), "\\2", hits, perl = TRUE))
  })
  return(unique(xml_decode(unlist(found))))
}
