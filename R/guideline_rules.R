# The rules guidelines_valid and guidelines_covered, each a function of the
# shape of the argument fn of checkit::rule(): fn(path, files, ...) gives a
# data.frame with the columns rule, status, path and detail, one row for
# each finding. Zero rows means PASS. `files` is the scope of checkit. The
# rules read the disk, so they do not use it.

# The number of problems that one finding of guidelines_valid names. The
# detail counts the rest.
guideline_problems_shown <- 3

# The findings of the rule `rule` with the status `status`, one row for each
# element of `path`.
guideline_row <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# The one SKIP row of the rule `rule` when the folder `guidelines` holds no
# checklist file.
no_guidelines_row <- function(rule, guidelines) {
  return(guideline_row(
    rule,
    "SKIP",
    "",
    paste0("there is no checklist file ", guidelines, "/*.yml")
  ))
}

# The rule guidelines_valid: each checklist file <guidelines>/<x>.yml
# follows the checklist schema, with the extra item keys `keys`. One FAIL
# per file that breaks it, with up to guideline_problems_shown problems and
# the count of the rest. One SKIP when there is no checklist file.
rule_guidelines_valid <- function(
  path,
  files,
  guidelines = "guidelines",
  keys = c("not_applicable", "reported_in")
) {
  check_guideline_args(guidelines, keys)
  checked <- check_guidelines(path, guidelines, keys)
  if (length(checked) == 0) {
    return(no_guidelines_row("guidelines_valid", guidelines))
  }
  bad <- Filter(function(x) return(length(x[["problems"]]) > 0), checked)
  detail <- vapply(
    names(bad),
    function(f) {
      p <- bad[[f]][["problems"]]
      shown <- utils::head(p, guideline_problems_shown)
      rest <- length(p) - length(shown)
      return(paste0(
        f,
        ": ",
        paste(shown, collapse = "; "),
        if (rest > 0) paste0("; and ", rest, " more")
      ))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(guideline_row("guidelines_valid", "FAIL", names(bad), detail))
}

# The rule guidelines_covered: each result item of the valid checklist files
# has a block, and each tag of a block names an item. The blocks are those
# of `blocks_file` for the newest label of newest_label(), the version that
# the manuscript reads. Their tags are the literal items of each call of
# `block_call`, read without running code. A broken checklist file gives no
# finding here, because guidelines_valid fails it, and a tag of its id gives
# none either. Returns one WARN per result item without a block, with the
# path of its checklist file, and one WARN per tag with no item, with the
# path of the blocks file.
#
# When `keys` holds not_applicable, a result item with that key needs no
# block, and a tag of such an item gives one WARN, with the path of the
# blocks file.
#
# One SKIP when there is no checklist file, also when a block has a tag. One
# SKIP when `blocks_file` is absent and there is no WARN.
rule_guidelines_covered <- function(
  path,
  files,
  guidelines = "guidelines",
  keys = c("not_applicable", "reported_in"),
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  block_call = "writeit::block"
) {
  check_guideline_args(guidelines, keys)
  checked <- check_guidelines(path, guidelines, keys)
  ok <- vapply(
    checked,
    function(x) return(length(x[["problems"]]) == 0),
    logical(1)
  )
  items <- do.call(
    rbind,
    c(
      list(empty_guidelines(keys)),
      unname(lapply(checked[ok], function(x) return(x[["items"]])))
    )
  )
  broken <- vapply(checked[!ok], function(x) return(x[["id"]]), character(1))
  label <- newest_label(path, versions, version_pattern)
  tags <- covered_tags(path, label, blocks_file, block_call)
  if (length(checked) == 0) {
    return(no_guidelines_row("guidelines_covered", guidelines))
  }
  where <- tags$file
  known <- paste0(items$id, ":", items$item, recycle0 = TRUE)
  skipped <- not_applicable_tags(items, tags, where, guidelines)
  items <- items[!known %in% skipped$tags, , drop = FALSE]
  result <- items[items$kind == "result", , drop = FALSE]
  result_tags <- paste0(result$id, ":", result$item, recycle0 = TRUE)
  result <- result[!duplicated(result_tags), , drop = FALSE]
  bare <- result[
    !paste0(result$id, ":", result$item, recycle0 = TRUE) %in% tags$tag,
    ,
    drop = FALSE
  ]
  rows <- guideline_row(
    "guidelines_covered",
    "WARN",
    bare$file,
    paste0(
      bare$file,
      ": no block of ",
      where,
      " names the result item ",
      bare$id,
      ":",
      bare$item,
      " in its items",
      recycle0 = TRUE
    )
  )
  unknown <- !tags$tag %in% known & !sub(":.*$", "", tags$tag) %in% broken
  extra <- guideline_row(
    "guidelines_covered",
    "WARN",
    rep(where, sum(unknown)),
    paste0(
      where,
      ": the block \"",
      tags$block[unknown],
      "\" names ",
      tags$tag[unknown],
      ", and no file ",
      guidelines,
      "/*.yml has that item",
      recycle0 = TRUE
    )
  )
  out <- rbind(rows, extra, skipped$rows)
  if (nrow(out) == 0 && !utils::file_test("-f", file.path(path, where))) {
    return(guideline_row(
      "guidelines_covered",
      "SKIP",
      where,
      paste0("there is no file ", where)
    ))
  }
  return(out)
}

# The tags "<id>:<item>" of the items `items` of guidelines_covered with the
# key not_applicable, and one WARN of guidelines_covered for each tag of the
# blocks `tags` of covered_tags() that names such an item. `where` is the
# path of the blocks file, and `guidelines` the folder of the checklist
# files. Items without the column not_applicable give none.
not_applicable_tags <- function(items, tags, where, guidelines) {
  na <- if (is.null(items[[guideline_na_key]])) {
    rep(FALSE, nrow(items))
  } else {
    !is.na(items[[guideline_na_key]])
  }
  skip <- unique(paste0(items$id[na], ":", items$item[na], recycle0 = TRUE))
  hit <- tags$tag %in% skip
  rows <- guideline_row(
    "guidelines_covered",
    "WARN",
    rep(where, sum(hit)),
    paste0(
      where,
      ": the block \"",
      tags$block[hit],
      "\" names ",
      tags$tag[hit],
      ", which is tagged but marked not applicable in ",
      guidelines,
      "/*.yml",
      recycle0 = TRUE
    )
  )
  return(list(tags = skip, rows = rows))
}

# The tags of the blocks of the blocks file `blocks_file` for the label
# `label` of the project in `path`: `file`, the blocks file relative to
# `path`; `tag` and `block`, each tag of the literal items of a call of
# `block_call` and the name of that block. When `label` is NA and
# `blocks_file` holds {version}, `file` is `blocks_file` as it is and there
# is no tag. A blocks file that is missing or that gives no list of named
# blocks gives no tag.
covered_tags <- function(path, label, blocks_file, block_call) {
  if (!is_nonempty_string(block_call)) {
    stop(
      "`block_call` must be one string, such as \"writeit::block\".",
      call. = FALSE
    )
  }
  out <- list(file = blocks_file, tag = character(0), block = character(0))
  templated <- grepl("{version}", blocks_file, fixed = TRUE)
  if (is.na(label) && templated) {
    return(out)
  }
  if (!is.na(label)) {
    out$file <- fill_template(blocks_file, label)
  }
  elements <- blocks_elements_of_file(
    file.path(path, out$file),
    str2lang(block_call)
  )
  for (name in names(elements)) {
    tags <- block_items(elements[[name]])
    out$tag <- c(out$tag, tags)
    out$block <- c(out$block, rep(name, length(tags)))
  }
  return(out)
}

# The strings of the argument items of the element `e` of
# blocks_elements_of_file(): character(0) for a block call without items,
# and NULL when `e` is no block call, when its arguments do not match
# block(), or when items is not a literal c() of strings. An argument
# items = NULL is no literal c(), so it is not taken as absent.
block_items <- function(e) {
  if (!e$is_block || is.null(e$args)) {
    return(NULL)
  }
  if (!"items" %in% names(e$args)) {
    return(character(0))
  }
  return(literal_items(e$args[["items"]]))
}

# The strings of the code `x` of the argument items of a block call: the
# strings of a call c() whose arguments are each one string without a name,
# and else NULL. c() gives an empty vector.
literal_items <- function(x) {
  if (!is.call(x) || !identical(x[[1]], as.name("c"))) {
    return(NULL)
  }
  parts <- as.list(x)[-1]
  if (!is.null(names(parts)) && any(nzchar(names(parts)))) {
    return(NULL)
  }
  strings <- vapply(
    parts,
    function(p) return(is.character(p) && length(p) == 1 && !is.na(p)),
    logical(1)
  )
  if (!all(strings)) {
    return(NULL)
  }
  return(as.character(unlist(parts)))
}
