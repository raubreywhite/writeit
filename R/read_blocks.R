#' Read the blocks file
#'
#' `read_blocks()` reads the values that [write_blocks()] wrote. It stops when
#' the results file or the code of the blocks changed after the write.
#'
#' @param path The path of the blocks file.
#' @param blocks_file The path of the R file that assigns `blocks`.
#'   `read_blocks()` parses this file and does not run it.
#' @param results_file `NULL`, or the path of the results file that the values
#'   come from. `NULL` takes the file that the stamp names.
#' @param blocks_only `TRUE` for a project that has the blocks file and no
#'   results file, because the results stay on a server. An absent
#'   `results_file` then does not stop. A `results_file` that is there is
#'   compared also with `TRUE`. A stamp without `results_md5` needs `TRUE`.
#' @details
#' `read_blocks()` compares the stamp of the values, see [blocks_stamp()],
#' with the files on the disk. It stops in each of these cases:
#' - `path` is absent, or its values have no stamp or a stamp that is not
#'   valid.
#' - The names of the values are not the names of the blocks with a `fn` in
#'   `blocks_file`. A block with only an [external()] has no value. The order does not count,
#'   so a block MAY move in the list `blocks`.
#' - The digest of the value code in `blocks_file` is not `code_md5`.
#' - The md5 of `results_file` is not `results_md5`.
#' - `results_file` is absent, and `blocks_only` is `FALSE`.
#' - The stamp has no `results_md5`, and `blocks_only` is `FALSE`.
#'
#' `read_blocks()` does not compare the analysis files with `source_md5`. The
#' rule `results_current` of [check_all()] and [draw_blocks()] do.
#'
#' Then run [make_blocks()] again. The same check serves [write_blocks()],
#' [txt()], [draw_blocks()], [make_checklists()] and the rule `check_blocks`.
#'
#' When the element `fake` of the stamp is `TRUE`, `read_blocks()` marks a
#' knitr document. It puts `**FAKE DATA**` at the top of the output, after a
#' YAML header. A document gets the mark once. Outside knitr,
#' `read_blocks()` adds no mark.
#' @return The values: the list that [write_blocks()] wrote, with the stamp
#'   as its attribute `writeit_blocks`.
#' @examples
#' folder <- tempfile()
#' dir.create(folder)
#' blocks_file <- file.path(folder, "blocks.R")
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  estimates = writeit::block(",
#'     "    function(results) return(results$estimates),",
#'     "    format = \"ci\"",
#'     "  )",
#'     ")"
#'   ),
#'   blocks_file
#' )
#' results_file <- file.path(folder, "results.qs2")
#' run <- file.path(folder, "run.R")
#' writeLines("# The run script.", run)
#' write_results(
#'   list(estimates = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
#'   results_file,
#'   version = "v001",
#'   source_md5 = c(run.R = unname(tools::md5sum(run)))
#' )
#' path <- file.path(folder, "blocks.qs2")
#' make_blocks(results_file, blocks_file, path, home = folder)
#' read_blocks(path, blocks_file)$estimates
#' unlink(folder, recursive = TRUE)
#' @family blocks
#' @export
read_blocks <- function(
  path,
  blocks_file,
  results_file = NULL,
  blocks_only = FALSE
) {
  if (!is_one_string(path) || !file.exists(path)) {
    stop(
      "There is no ",
      format(path),
      ". Write it with writeit::make_blocks().",
      call. = FALSE
    )
  }
  if (!is_one_string(blocks_file)) {
    stop(
      "`blocks_file` must be one string, the path of the R file that assigns ",
      "blocks.",
      call. = FALSE
    )
  }
  # The session keeps the values, except when a change in place could reach them.
  values <- cached_read(
    "values",
    path,
    function() return(qs2::qs_read(path)),
    keep = is_copied_value
  )
  fault <- values_fault(
    values,
    blocks_file,
    results_file,
    blocks_only,
    folder = dirname(path)
  )
  if (!is.null(fault)) {
    stop(path, ": ", fault, ".", call. = FALSE)
  }
  if (attr(values, stamp_attribute)[["fake"]]) {
    mark_fake_document()
  }
  return(values)
}

#' Make the stamp of a blocks file
#'
#' `blocks_stamp()` gives the stamp that binds block values to the results
#' file and to the code of the blocks. [make_blocks()] makes the stamp itself.
#' Call `blocks_stamp()` only to carry the values through another file, such as
#' a text export from a server, and then give the stamp to [write_blocks()].
#'
#' @param results_file The path of the results file. It MUST have a manifest,
#'   as [write_results()] writes.
#' @param blocks_file The path of the R file that assigns `blocks`.
#'   `blocks_stamp()` parses this file and does not run it.
#' @param path The path of the blocks file that gets the stamp. Its folder MUST
#'   exist. The stamp gives the results file relative to this folder.
#' @param run_all As in [make_blocks()]. Give the value with which the values were
#'   made.
#' @details
#' A definition of `blocks.R` is drawing code when its name starts with `draw_`, in
#' any case, such as `draw_theme()` or `DRAW_COLOURS`. Each other definition is
#' value code.
#'
#' `results_md5` is the md5 of the bytes of the results file. A results file
#' written again with the same bytes has the same md5.
#'
#' `code_md5` is one digest for all values, from the parsed `blocks_file`. It
#' covers the value code, and the arguments `fn`, `digits` and `parts` of each block, in
#' the order of the file. A reader takes the blocks in the order of the values, so a block that
#' moved needs no new values. It does not cover the drawing code, the names of the
#' blocks, `format`, `items`, `figure`, `table`, the comments and the line breaks.
#' So a new figure number or a new theme needs no new values. [read_blocks()]
#' compares the names of the blocks apart from the digest.
#'
#' @section Value code and drawing code:
#' A definition is a function or a constant that `blocks_file` assigns. Its name
#' tells what it is:
#' - The `fn` of a block is value code, and it MUST NOT name a `draw_` definition,
#'   as a symbol or anywhere in a string, such as `"draw_f(x)"`. Nor may another
#'   definition of value code. A longer name in a string, such as `"draw_f2"`,
#'   counts as `draw_f` too.
#'   [make_blocks()], each reader and the rule `blocks_list` stop or fail with the
#'   line. A name that the code puts together, such as `paste0("draw_", k)`, is
#'   not found.
#' - The `fn` of a [figure()] that is `function(...)` is drawing code. When it is a
#'   name, it MUST be that of a `draw_` definition.
#' - Drawing code MAY call value code. A change of value code makes the numbers and
#'   the drawings old.
#'
#' @section The shape of the blocks file:
#' The digest shows each change of a block only when the file has this shape:
#' - The top level holds only assignments `<name> <- function(...)`, assignments
#'   of a constant and one assignment `blocks <- list(...)`. It assigns each name
#'   once. Comments are free.
#' - The expression of a constant holds only literals, `c()`, `list()`,
#'   `stats::setNames()`, arithmetic and names that the file assigns before it.
#'   An example is `sizes <- c(small = 2, large = 2 * 3)`.
#' - Each element of `blocks` has a name of its own and is a call
#'   `writeit::block()`.
#' - `fn` is `function(...)`, or the name of a function that the file assigns
#'   before `blocks`. A block with only an [external()] has no `fn`.
#' - `format` is one string. A block with a `figure` or an [external()], and
#'   no [table_sheet()], MAY leave it out.
#' - `items` is one string, or `c()` of one or more strings. `digits` is a
#'   number. `parts` is a call `list()` of constants, of `c()` of constants and of such lists.
#' - `figure` is a call `writeit::figure()` and `table` is a call
#'   `writeit::table_sheet()`. Each MAY be a call `writeit::external()`. Their arguments are constants or `c()` of
#'   constants. The `fn` of a figure is `function(...)`, or the name of a function
#'   that starts with `draw_` and that the file assigns before `blocks`.
#' - No definition has the name `list`, `c`, `function`, `::`, `<-`, `=`, `(` or
#'   that of an arithmetic operator.
#'
#' So a call such as `library()`, `source()` or `rm()` is not allowed at the top
#' level. [make_blocks()], `blocks_stamp()`, each reader and the
#' rule `blocks_list` stop or fail on a file of another shape, and name the
#' line.
#'
#' **`code_md5` does not cover a function or a constant of another file.** The
#' element `source_md5` covers the analysis files, see [make_blocks()].
#'
#' @section The digest in each session:
#' The digest comes from the parsed code and never from a function in memory.
#' So it is the same in RStudio, Rscript and knitr, on each platform, and with
#' the line ends LF and CR LF. A number of a definition counts as the text of the
#' file, so a change from `16` to `0x10` gives another digest.
#' @return A list with these 11 elements:
#'   - `schema`: `2L`, the version of this list.
#'   - `results_md5`: 32 lower-case hex digits. It MAY be `NULL` in a stamp that
#'     you make, for values whose results file has no known md5. Each reader then
#'     needs `blocks_only = TRUE`.
#'   - `results_file`: the path of the results file relative to the folder of the
#'     blocks file, with slashes. Each reader finds the results file with it.
#'   - `code_md5`: 32 lower-case hex digits.
#'   - `source_md5`: the element of the manifest, the md5 of each analysis file.
#'   - `run_all`: `TRUE` or `FALSE`, the argument of [make_blocks()].
#'     [draw_blocks()] runs the same analysis files with it.
#'   - `version`, `scenario` and `sim`: the elements of the manifest of the
#'     results file with these names, or `NULL`. A version `NA` gives `NULL`.
#'     `version` and `scenario` are one string, and `sim` is one whole number of 1
#'     or more. The argument `manifest_extra` of [write_results()] adds `scenario` and `sim`.
#'   - `fake`: the element `fake` of the manifest, `TRUE` for fake data, or
#'     `FALSE` when the manifest has none.
#'   - `manifest_extra`: a named list of the other elements that `manifest_extra`
#'     of [write_results()] added.
#' @examples
#' folder <- tempfile()
#' dir.create(folder)
#' blocks_file <- file.path(folder, "blocks.R")
#' writeLines(
#'   c(
#'     "blocks <- list(",
#'     "  estimates = writeit::block(",
#'     "    function(results) return(results$estimates),",
#'     "    format = \"ci\"",
#'     "  )",
#'     ")"
#'   ),
#'   blocks_file
#' )
#' results_file <- file.path(folder, "results.qs2")
#' write_results(
#'   list(estimates = data.frame(est = 0.8, lo = 0.46, hi = 1.16)),
#'   results_file,
#'   version = "v001",
#'   source_md5 = c(run.R = "fedcba9876543210fedcba9876543210"),
#'   manifest_extra = list(scenario = "null", sim = 1L, fake = TRUE)
#' )
#' str(blocks_stamp(results_file, blocks_file))
#' unlink(folder, recursive = TRUE)
#' @family blocks
#' @export
blocks_stamp <- function(
  results_file,
  blocks_file,
  path = file.path(dirname(results_file), "blocks.qs2"),
  run_all = FALSE
) {
  check_run_all(run_all)
  code <- blocks_code(blocks_file)
  if (!is.null(code$fault)) {
    stop(code$fault, call. = FALSE)
  }
  read <- read_with_md5(results_file)
  return(stamp_of(read, code$md5, results_file, path, run_all))
}

# The name of the attribute of the values that holds the stamp, and the
# names of the elements of the stamp.
stamp_attribute <- "writeit_blocks"
stamp_fields <- c(
  "schema",
  "results_md5",
  "results_file",
  "code_md5",
  "source_md5",
  "run_all",
  "version",
  "scenario",
  "sim",
  "fake",
  "manifest_extra"
)

# The md5 and the object of the results file `file`, as list(md5, results).
# The md5 comes before the read, so a file that changes between the two gives
# a stamp that no reader accepts.
read_with_md5 <- function(file) {
  if (!is_one_string(file) || !utils::file_test("-f", file)) {
    stop(
      "There is no results file ",
      format(file),
      ". Write it with writeit::write_results().",
      call. = FALSE
    )
  }
  md5 <- unname(tools::md5sum(file))
  return(list(md5 = md5, results = qs2::qs_read(file)))
}

# The stamp for `read`, the value of read_with_md5() of `file`, and the
# digest `code_md5`, for the blocks file `path`. Each element of manifest_extra is
# in the stamp once: scenario, sim and fake on their own, and the others in
# `manifest_extra`. Stops on a results file without a manifest, and on a
# manifest field that is not valid.
stamp_of <- function(read, code_md5, file, path, run_all) {
  manifest <- manifest_of(read$results)
  if (!is.list(manifest)) {
    stop(
      file,
      " has no manifest. Write it again with writeit::write_results().",
      call. = FALSE
    )
  }
  fake <- manifest[["fake"]]
  version <- manifest[["version"]]
  if (is.atomic(version) && length(version) == 1 && is.na(version)) {
    version <- NULL
  }
  own <- c(manifest_core, "scenario", "sim", "fake")
  extra <- setdiff(names(manifest), own)
  stamp <- list(
    schema = 2L,
    results_md5 = read$md5,
    results_file = relative_file(file, path),
    code_md5 = code_md5,
    source_md5 = manifest[["source_md5"]],
    run_all = run_all,
    version = version,
    scenario = manifest[["scenario"]],
    sim = manifest[["sim"]],
    fake = if (is.null(fake)) FALSE else fake,
    manifest_extra = if (length(extra) == 0) list() else manifest[extra]
  )
  fault <- stamp_fault(stamp)
  if (!is.null(fault)) {
    stop("The manifest of ", file, " is not valid: ", fault, call. = FALSE)
  }
  return(stamp)
}

# What is wrong with the stamp `stamp`, or NULL.
stamp_fault <- function(stamp) {
  if (!is.list(stamp) || !identical(names(stamp), stamp_fields)) {
    return(paste0(
      "the stamp MUST be a list with the elements ",
      paste(stamp_fields, collapse = ", "),
      ", as writeit::blocks_stamp() gives"
    ))
  }
  is_md5 <- function(x) {
    return(is_one_string(x) && grepl("^[0-9a-f]{32}$", x))
  }
  ok <- c(
    schema = identical(stamp[["schema"]], 2L),
    results_md5 = is.null(stamp[["results_md5"]]) ||
      is_md5(stamp[["results_md5"]]),
    results_file = is_relative_file(stamp[["results_file"]]),
    code_md5 = is_md5(stamp[["code_md5"]]),
    source_md5 = length(source_md5_failure(stamp)) == 0,
    run_all = isTRUE(stamp[["run_all"]]) || isFALSE(stamp[["run_all"]]),
    version = is.null(stamp[["version"]]) || is_one_string(stamp[["version"]]),
    scenario = is.null(stamp[["scenario"]]) ||
      is_one_string(stamp[["scenario"]]),
    sim = is.null(stamp[["sim"]]) || is_count(stamp[["sim"]]),
    fake = isTRUE(stamp[["fake"]]) || isFALSE(stamp[["fake"]]),
    manifest_extra = is_named_list(stamp[["manifest_extra"]])
  )
  if (all(ok)) {
    return(NULL)
  }
  want <- c(
    schema = "2L",
    results_md5 = "32 lower-case hex digits, or NULL",
    results_file = "one path relative to the folder of the blocks file",
    code_md5 = "32 lower-case hex digits",
    source_md5 = "a named character vector of md5 values, each name once",
    run_all = "TRUE or FALSE",
    version = "one string or NULL",
    scenario = "one string or NULL",
    sim = "one whole number of 1 or more, or NULL",
    fake = "TRUE or FALSE",
    manifest_extra = "a list with a unique name for each element"
  )
  bad <- stamp_fields[!ok][1]
  return(paste0("the element ", bad, " of the stamp MUST be ", want[[bad]]))
}

# TRUE when `x` is one path that is not absolute.
is_relative_file <- function(x) {
  return(is_nonempty_string(x) && !grepl("^([/\\\\~]|[A-Za-z]:)", x))
}

# The path of the file `file` relative to the folder of the file `path`, with
# slashes. Both folders MUST exist. normalizePath() gives one spelling of each
# folder first, and Windows does not tell capital letters from small ones.
relative_file <- function(
  file,
  path,
  windows = .Platform$OS.type == "windows"
) {
  parts <- function(x) {
    dir <- dirname(x)
    if (!dir.exists(dir)) {
      stop("There is no folder ", dir, ".", call. = FALSE)
    }
    return(strsplit(normalizePath(dir, winslash = "/"), "/+")[[1]])
  }
  return(paste(
    c(relative_parts(parts(file), parts(path), windows), basename(file)),
    collapse = "/"
  ))
}

# The steps from the folder with the parts `from` to the folder with the parts
# `to`. Stops when they are on two drives of Windows, or on two network shares.
relative_parts <- function(to, from, windows) {
  one_case <- if (windows) tolower else identity
  n <- min(length(to), length(from))
  same <- one_case(to[seq_len(n)]) == one_case(from[seq_len(n)])
  shared <- sum(cumprod(same))
  # A network share starts with two slashes, a server and a share.
  root <- if (windows && identical(to[1], "")) 3 else 1
  if (shared < root) {
    stop(
      "The results file and the blocks file MUST be on the same drive.",
      call. = FALSE
    )
  }
  return(c(rep("..", length(from) - shared), to[-seq_len(shared)]))
}

# What is wrong with the block values `values`, or NULL. The one check of
# write_blocks(), read_blocks() and the rule check_blocks; txt(),
# draw_blocks() and the other readers call read_blocks(). It checks the list
# and its stamp, and compares them with the file `blocks_file` and the file
# `results_file`. A NULL `results_file` is the one that the stamp names, relative
# to `folder`, the folder of the blocks file. An absent results file is a fault
# unless `blocks_only` is TRUE. Only write_blocks() gives `stamp_only = TRUE`, which compares with no
# file. A NULL `blocks_file` is a fault, and never skips the comparison.
values_fault <- function(
  values,
  blocks_file,
  results_file = NULL,
  blocks_only = FALSE,
  stamp_only = FALSE,
  folder = "."
) {
  again <- ". Make the values again with writeit::make_blocks()"
  if (!is_named_list(values)) {
    return(paste(
      "values MUST be a list, not a data.frame, with a unique name for",
      "each element that is not NA and not empty"
    ))
  }
  stamp <- attr(values, stamp_attribute, exact = TRUE)
  if (is.null(stamp)) {
    return(paste0(
      "the values have no attribute ",
      stamp_attribute,
      ", so nothing tells which results and which code they come from",
      again
    ))
  }
  fault <- stamp_fault(stamp)
  if (!is.null(fault) || stamp_only) {
    return(fault)
  }
  code <- blocks_code(blocks_file)
  if (!is.null(code$fault)) {
    return(code$fault)
  }
  have <- as.character(names(values))
  if (!setequal(have, code$names)) {
    return(paste0(
      "the names of the values are ",
      names_text(have),
      ", and the names of the blocks of ",
      blocks_file,
      " are ",
      names_text(code$names),
      again
    ))
  }
  # The stamp has the order of the blocks when the values were made.
  if (!identical(ordered_md5(code, have), stamp[["code_md5"]])) {
    return(paste0(
      "the code of the values in ",
      blocks_file,
      " changed after the values were made",
      again
    ))
  }
  return(results_fault(stamp, results_file, blocks_only, folder))
}

# What is wrong with the results file `results_file` for the stamp `stamp`,
# or NULL. The arguments are those of values_fault().
results_fault <- function(stamp, results_file, blocks_only, folder) {
  if (is.null(results_file)) {
    results_file <- file.path(folder, stamp[["results_file"]])
  }
  if (!is_one_string(results_file)) {
    return("`results_file` must be one string, the path of the results file")
  }
  if (is.null(stamp[["results_md5"]])) {
    if (isTRUE(blocks_only)) {
      return(NULL)
    }
    return(paste0(
      "the stamp has no results_md5, so nothing shows which results the values ",
      "come from. Set blocks_only to TRUE when the project has only its blocks"
    ))
  }
  if (!utils::file_test("-f", results_file)) {
    if (isTRUE(blocks_only)) {
      return(NULL)
    }
    return(paste0(
      "the results file ",
      results_file,
      " is absent, so nothing shows that the values are current. Give its ",
      "path as results_file, or set blocks_only to TRUE when the project has ",
      "only its blocks"
    ))
  }
  if (identical(unname(tools::md5sum(results_file)), stamp[["results_md5"]])) {
    return(NULL)
  }
  return(paste0(
    "the values do not come from ",
    results_file,
    " as it is now, because its md5 differs. Make the values again with ",
    "writeit::make_blocks()"
  ))
}

# The code of the blocks of the file `file`, read without running it, as
# list(names, md5, tokens, shape, fault): the names of the blocks with a fn in order, code_md5 of
# blocks_stamp(), its tokens as list(values, blocks), and the value of blocks_shape(). `fault` is NULL, or the first fault of blocks_shape() with its
# line, and then there is no digest. A block without a fn has no value, so nothing of
# it is in the names or in the digest. The session keeps the value, as
# blocks_shape() does.
blocks_code <- function(file) {
  if (!is_one_string(file) || !utils::file_test("-f", file)) {
    return(list(fault = paste0("there is no blocks file ", format(file))))
  }
  return(cached_read("code", file, function() return(code_of_shape(file))))
}

# The value of blocks_code() for the file `file`, which exists.
code_of_shape <- function(file) {
  shape <- blocks_shape(file)
  if (length(shape$line) > 0) {
    return(list(
      fault = paste0(file, ":", shape$line[1], ": ", shape$problem[1])
    ))
  }
  values <- shape$tokens[value_definitions(shape)]
  with_fn <- Filter(
    function(e) return(!is.null(e$args[["fn"]])),
    shape$elements
  )
  blocks <- lapply(with_fn, function(e) {
    return(c(
      "block",
      code_tokens(e$args[["fn"]]),
      code_tokens(e$args[["digits"]]),
      # A block without parts keeps the digest that it had before block() took them.
      if (!is.null(e$args[["parts"]])) {
        c("parts", code_tokens(e$args[["parts"]]))
      }
    ))
  })
  return(list(
    names = as.character(names(with_fn)),
    md5 = tokens_md5(all_tokens(c(values, blocks))),
    tokens = list(values = values, blocks = blocks),
    shape = shape,
    fault = NULL
  ))
}

# code_md5 of the value `code` of blocks_code() with its blocks in the order `names`, the
# names of all of them.
ordered_md5 <- function(code, names) {
  if (identical(names, code$names)) {
    return(code$md5)
  }
  tokens <- c(code$tokens$values, code$tokens$blocks[names])
  return(tokens_md5(all_tokens(tokens)))
}

# The parsed code `x` as a character vector, one token for each name,
# constant and bracket. It does not use deparse(), whose text depends on the
# options scipen and keep.source and on the version of R.
#
# The parsed value of a number depends on the platform: 1.7976931348623157e308 is
# Inf on a Mac with an Arm processor. So a number of a function, with `numbers`
# FALSE, gives its type only, and number_tokens() gives its text in the file. A
# number of a constant counts as its text too, see definition_tokens(). A number in
# the declaration of a block, such as the width of a figure, counts with 15 digits.
# Its last bit can differ: 0.747863 has two values on two platforms.
code_tokens <- function(x, numbers = TRUE) {
  if (is.symbol(x)) {
    return(byte_token("name", as.character(x)))
  }
  if (is.call(x) || (is.pairlist(x) && !is.null(x))) {
    return(call_tokens(x, numbers))
  }
  return(constant_token(x, numbers))
}

# The token of the constant `x`, for code_tokens().
constant_token <- function(x, numbers) {
  if (is.numeric(x) || is.complex(x)) {
    return(paste(typeof(x), if (numbers) number_text(x, 15)))
  }
  if (length(x) == 1 && is.na(x)) {
    return(paste("missing", typeof(x)))
  }
  return(byte_token(typeof(x), as.character(x)))
}

# The numbers `x` as text that is exact and the same on each platform. The
# format "%a" is not: Linux and macOS write 4.9e-324 with other digits. The
# format "%d" does not depend on the option scipen, as as.character() does. With
# 17 `digits`, each double has its own text.
number_text <- function(x, digits = 17) {
  if (is.complex(x)) {
    return(paste(number_text(Re(x), digits), number_text(Im(x), digits)))
  }
  return(sprintf(if (is.integer(x)) "%d" else paste0("%.", digits, "g"), x))
}

# The text of each number of the code with the source reference `srcref`, in
# the order of the file. R puts the parts of a call with -> or |> in another
# order, so these signs are in the text too.
number_tokens <- function(srcref) {
  data <- utils::getParseData(attr(srcref, "srcfile"))
  at <- as.integer(srcref)
  after <- data$line1 > at[7] | (data$line1 == at[7] & data$col1 >= at[5])
  before <- data$line2 < at[8] | (data$line2 == at[8] & data$col2 <= at[6])
  kinds <- c("NUM_CONST", "RIGHT_ASSIGN", "PIPE", "PLACEHOLDER")
  data <- data[after & before & data$token %in% kinds, , drop = FALSE]
  return(paste(
    "source",
    data$text[order(data$line1, data$col1)],
    recycle0 = TRUE
  ))
}

# The tokens of the call or the formal arguments `x`, for code_tokens().
call_tokens <- function(x, numbers) {
  parts <- as.list(x)
  out <- "("
  if (is.call(x) && identical(x[[1]], as.name("function"))) {
    # The fourth part is the source reference. That of the outermost function
    # covers the functions in it.
    if (numbers) {
      out <- c(number_tokens(parts[[4]]), out)
    }
    parts <- parts[1:3]
    numbers <- FALSE
  }
  labels <- names(parts)
  for (i in seq_along(parts)) {
    if (!is.null(labels) && nzchar(labels[i])) {
      out <- c(out, byte_token("label", labels[i]))
    }
    # An empty argument, as in x[, 1], cannot be passed to a function.
    empty <- identical(parts[[i]], quote(expr = ))
    out <- c(out, if (empty) "empty" else code_tokens(parts[[i]], numbers))
  }
  return(c(out, ")"))
}

# One token for the text `text` of the type `type`: the bytes of the text in
# hexadecimal, so no two texts give one token, in each locale. enc2utf8() would
# give "<e5>" for the byte e5 in the locale C.
byte_token <- function(type, text) {
  return(paste(c(type, charToRaw(paste(text, collapse = ""))), collapse = " "))
}

# The md5 of the tokens `tokens`.
tokens_md5 <- function(tokens) {
  return(raw_md5(charToRaw(paste(tokens, collapse = "\n"))))
}

# The md5 of the bytes `bytes`.
raw_md5 <- function(bytes) {
  file <- tempfile()
  on.exit(unlink(file), add = TRUE)
  writeBin(bytes, file)
  return(unname(tools::md5sum(file)))
}

# The names `x` as one text: each name in quotes, separated by commas, or
# "none".
names_text <- function(x) {
  if (length(x) == 0) {
    return("none")
  }
  return(paste(encodeString(x, quote = "\""), collapse = ", "))
}

# The text at the top of a knitr document that reads fake values.
fake_document_label <- "**FAKE DATA**"

# During knitr::knit(), adds a document hook that puts fake_document_label
# at the top of the output, after a YAML header. A knitr option records the
# hook, so it adds the hook once for each document. It keeps the document
# hook that was there. Outside knitr it does nothing.
mark_fake_document <- function() {
  if (!isTRUE(getOption("knitr.in.progress"))) {
    return(invisible(NULL))
  }
  if (isTRUE(knitr::opts_knit$get("writeit_fake_marked"))) {
    return(invisible(NULL))
  }
  knitr::opts_knit$set(writeit_fake_marked = TRUE)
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
