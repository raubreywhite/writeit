# The static check of the rule blocks_list (D9): it parses the blocks file,
# the formatters file and the other code, and it runs no code of them. The
# blocks file and the formatters file are not in manifest$source_md5, so a
# change of them does not make the results stale. This check makes sure
# that the run never depends on them.
#
# A place is "<file>:<line>". "Other code" is the files of files$code of
# the checkit scope that `others` selects, without the blocks file, the
# formatters file and `script`.

# The rule blocks_list: for the newest label of `versions` and
# `version_pattern`, and for each label of handover_needs(), with {version}
# filled in `blocks_file`, `formatters_file`, `script` and `others`. Labels
# that give the same four values are checked once:
# - only `blocks_file` assigns `blocks`, and the file has the shape of
#   blocks_shape(), the check that make_blocks() and each reader use too.
# - each format names a function of `formatters_file` or a house formatter.
# - no other code and no `script` uses a name that `blocks_file` assigns
#   at its top level.
# - `formatters_file` has the shape of formatters_shape(), the check that
#   read_formatters() uses too, no other code assigns one of its names, and no code other than
#   `blocks_file` uses one of them.
# One FAIL row for each problem, with the file as the path. A `blocks_file`
# that is absent gives one FAIL row when handover_needs() gives a need of
# it, the values file `blocks_values` or the newest draft folder. With no
# need and no other problem it gives one SKIP row. An assignment of blocks
# in another file still fails. `script` is "" for no script, and it is
# never among the other code, so each use in it gives one finding.
# `others` holds glob templates with {version}; a file of files$code that
# one matches is other code. An empty `others` makes all of files$code
# other code, without the files of manuscript_code_pattern: the run of the analysis
# does not read them, so they MAY use the names of the blocks file. Without a label, the rule checks only that a draft has its
# `blocks_file`, and else gives one SKIP row "no version matches
# <versions>", as in the other handover rules.
rule_blocks_list_static <- function(
  path,
  files,
  versions = "results/*",
  version_pattern = "^(v[0-9]{3})$",
  blocks_file = "manuscript/blocks.R",
  formatters_file = "manuscript/formatters.R",
  script = "",
  others = character(0),
  blocks_values = "results/{version}/blocks.qs2",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$"
) {
  code <- files$code
  if (!is.character(code)) {
    stop(
      "`files` must be the checkit scope, a list with the element `code`.",
      call. = FALSE
    )
  }
  label <- newest_label(path, versions, version_pattern)
  needs <- handover_needs(
    path,
    versions,
    version_pattern,
    blocks_values,
    drafts,
    draft_pattern
  )
  absent <- absent_blocks_rows("blocks_list", path, needs, blocks_file)
  if (is.na(label)) {
    if (nrow(absent) > 0) {
      return(absent)
    }
    return(handover_row(
      "blocks_list",
      "SKIP",
      "",
      paste0("no version matches ", versions)
    ))
  }
  filled <- unique(lapply(unique(c(label, needs$label)), function(l) {
    return(list(
      blocks = fill_template(blocks_file, l),
      formatters = fill_template(formatters_file, l),
      script = fill_template(script, l),
      others = fill_template(others, l)
    ))
  }))
  found <- lapply(filled, function(x) {
    return(static_rows_of(path, code, x))
  })
  rows <- do.call(rbind, c(list(absent), found))
  bf <- fill_template(blocks_file, label)
  if (nrow(rows) == 0 && !utils::file_test("-f", file.path(path, bf))) {
    return(handover_row(
      "blocks_list",
      "SKIP",
      bf,
      paste0("there is no file ", bf)
    ))
  }
  return(rows)
}

# The FAIL rows of blocks_static_problems() for the filled templates `x` of
# one label: a list with `blocks`, `formatters`, `script` and `others`.
static_rows_of <- function(path, code, x) {
  code <- if (length(x$others) > 0) {
    keep <- paste0("^(", paste(glob_regex(x$others), collapse = "|"), ")$")
    code[grepl(keep, code)]
  } else {
    code[!grepl(manuscript_code_pattern, code)]
  }
  found <- blocks_static_problems(
    path,
    code,
    x$blocks,
    x$formatters,
    x$script
  )
  return(static_row(
    sub(":[0-9]+$", "", found$where),
    paste0(found$where, ": ", found$problem, recycle0 = TRUE)
  ))
}

# One FAIL row of the rule `rule` for each absent `blocks_file` of a label of
# `needs`, the value of handover_needs().
absent_blocks_rows <- function(rule, path, needs, blocks_file) {
  wanted <- fill_template_each(blocks_file, needs$label)
  gone <- !utils::file_test("-f", file.path(path, wanted))
  return(needed_rows(rule, wanted[gone], needs$by[gone]))
}

# The template `x` filled with each label of `labels`, one element for each.
fill_template_each <- function(x, labels) {
  return(vapply(
    labels,
    function(l) return(fill_template(x, l)),
    character(1),
    USE.NAMES = FALSE
  ))
}

# The FAIL rows of blocks_list, one for each element of `path`.
static_row <- function(path, detail) {
  return(data.frame(
    rule = rep("blocks_list", length(path)),
    status = rep("FAIL", length(path)),
    path = path,
    detail = detail
  ))
}

# Why a file of the blocks or the formatters MUST NOT change the results.
# `file` names the file.
source_md5_text <- function(file) {
  return(paste0("manifest$source_md5 leaves ", file, " out"))
}

# The problems of blocks_list: `where`, each as <file>:<line>, and
# `problem`, the text of each. `code` is files$code; `bf`, `ff` and
# `script` are the filled templates.
blocks_static_problems <- function(path, code, bf, ff, script) {
  others <- setdiff(code, c(bf, ff, script))
  script <- script[nzchar(script)]
  elsewhere <- blocks_assignments(path, sort(c(ff, others), method = "radix"))
  outside <- list(
    where = elsewhere,
    problem = rep(
      paste0(
        "blocks is assigned here. Assign it in ",
        bf,
        " only, because ",
        source_md5_text("that file")
      ),
      length(elsewhere)
    )
  )
  found <- list(
    outside,
    blocks_file_problems(path, bf, ff, others, script),
    formatters_file_problems(path, ff, others, script)
  )
  return(list(
    where = unlist(lapply(found, function(x) return(x$where))),
    problem = unlist(lapply(found, function(x) return(x$problem)))
  ))
}

# The expressions of the file `file` with their source references, or NULL
# when it is absent or does not parse. The file is UTF-8 in each locale, so
# code_md5 of blocks_stamp() is too.
parse_kept <- function(file) {
  if (!utils::file_test("-f", file)) {
    return(NULL)
  }
  # number_tokens() needs the parse data, which an option can turn off.
  old <- options(keep.parse.data = TRUE)
  on.exit(options(old), add = TRUE)
  return(tryCatch(
    parse(file, keep.source = TRUE, encoding = "UTF-8"),
    error = function(e) return(NULL)
  ))
}

# The first line of each expression of `exprs` of parse_kept().
expr_lines <- function(exprs) {
  return(vapply(
    attr(exprs, "srcref"),
    function(r) return(as.integer(r[[1]])),
    integer(1)
  ))
}

# The places, each as <file>:<line>, of the top-level assignments of blocks in
# the files `files` of `path`. A file that is absent or does not parse gives
# none.
blocks_assignments <- function(path, files) {
  where <- lapply(files, function(f) {
    exprs <- parse_kept(file.path(path, f))
    hit <- vapply(exprs, is_assignment_to, logical(1), name = "blocks")
    return(paste0(f, ":", expr_lines(exprs)[hit], recycle0 = TRUE))
  })
  return(as.character(unlist(where)))
}

# The arithmetic of a constant of blocks.R and formatters.R.
constant_arithmetic <- c("(", "+", "-", "*", "/", "^", "%%", "%/%")

# The functions of R that build blocks and constants in a blocks file. The file
# MUST NOT assign one, and sourced_blocks() takes them from R.
blocks_builders <- c(
  c("list", "c", "function", "::", "<-", "="),
  constant_arithmetic
)

# The one check of the shape of a blocks file, for make_blocks(),
# blocks_stamp(), each reader and the rule blocks_list. It parses the file
# `file` and runs none of its code. With this shape, the text of the file tells
# which function each block holds, so code_md5 shows each change. ?blocks_stamp
# gives the shape.
#
# The value is a list: `line` and `problem`, one for each fault, in the order of
# the file; `functions` and `constants`, the code of each one that the file
# assigns, named; `tokens`, the definition_tokens() of both, named, in the order of
# the file; `lines`, the line of each name; and `elements`, the block_element() of
# each block, named. A file without another fault gets that of
# drawing_name_fault(). `block_lines` gives the line of each element.
#
# The session keeps the value while the bytes of the file are the same, see
# cached_read().
blocks_shape <- function(file) {
  return(cached_read("blocks", file, function() {
    return(parse_blocks_shape(file))
  }))
}

# The value of blocks_shape(), from the file `file` as it is now.
parse_blocks_shape <- function(file) {
  exprs <- parse_kept(file)
  if (is.null(exprs)) {
    return(parse_fault(file))
  }
  out <- empty_shape()
  lines <- expr_lines(exprs)
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    problem <- top_level_problem(e, out$lines, basename(file))
    if (is.null(problem)) {
      name <- as.character(e[[2]])
      out$lines[[name]] <- lines[i]
      if (name == "blocks") {
        out$elements <- lapply(as.list(e[[3]])[-1], block_element)
        out$block_lines <- block_lines(attr(exprs, "srcref")[[i]])
        problem <- blocks_problem(out$elements, names(out$functions))
      } else {
        out <- add_definition(out, name, e[[3]], attr(exprs, "srcref")[[i]])
      }
    }
    out$line <- c(out$line, rep(lines[i], length(problem)))
    out$problem <- c(out$problem, problem)
  }
  if (length(out$line) > 0) {
    return(out)
  }
  fault <- if (is.null(out$elements)) {
    list(line = 1L, problem = "this file has no assignment blocks <- list(...)")
  } else {
    drawing_name_fault(out)
  }
  out$line <- as.integer(fault$line)
  out$problem <- as.character(fault$problem)
  return(out)
}

# The value of blocks_shape() and formatters_shape() for an empty file.
empty_shape <- function() {
  return(list(
    line = integer(0),
    problem = character(0),
    functions = list(),
    constants = list(),
    tokens = list(),
    lines = integer(0)
  ))
}

# The value `shape` with the function or the constant `name`, whose code is `code`
# and whose assignment has the source reference `ref`.
add_definition <- function(shape, name, code, ref) {
  kind <- if (is_function_code(code)) "functions" else "constants"
  # A constant NULL MUST NOT remove the element.
  shape[[kind]][name] <- list(code)
  shape$tokens[[name]] <- definition_tokens(name, code, ref)
  return(shape)
}

# The fault of blocks_shape() on the file `file` that does not parse: the
# first line of the message of the parser, and the line that it gives. It parses the
# text and not the file, because R cuts a long path in the message. The parser gives the line at which it stopped, as <line>:<column>.
parse_fault <- function(file) {
  if (!utils::file_test("-f", file)) {
    return(list(line = 1L, problem = "there is no such file"))
  }
  text <- tryCatch(
    {
      lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
      parse(text = lines, keep.source = TRUE, encoding = "UTF-8")
      ""
    },
    error = function(e) return(conditionMessage(e))
  )
  text <- sub("^<text>:", "", text)
  text <- trimws(strsplit(text, "\n", fixed = TRUE)[[1]][1])
  at <- regmatches(
    text,
    regexpr("(^|(?<=\\())[0-9]+(?=:[0-9]+)", text, perl = TRUE)
  )
  return(list(
    line = if (length(at) == 0) 1L else as.integer(at),
    problem = paste0("R cannot parse this file: ", text)
  ))
}

# What is wrong with the top-level expression `e` of the blocks file with the
# name `file`, or NULL. `seen` gives the line of each name that the file
# assigned before `e`.
top_level_problem <- function(e, seen, file) {
  if (!is_blocks_shape(e) && !is_constant_shape(e, names(seen))) {
    return(paste0(
      "the top level of ",
      file,
      " holds ",
      cut_code(e),
      ". It MUST hold only assignments of a name to function(...) or to a ",
      "constant, and one blocks <- list(...). ",
      constant_text
    ))
  }
  name <- as.character(e[[2]])
  if (name %in% blocks_builders) {
    return(paste0(
      "the top level of ",
      file,
      " assigns ",
      name,
      ", which builds blocks. Give the function another name"
    ))
  }
  if (name %in% names(seen)) {
    return(paste0(
      name,
      " is assigned here and on line ",
      seen[[name]],
      ". Assign each name once"
    ))
  }
  return(NULL)
}

# The one check of the shape of a formatters file, for read_formatters() and the
# rule blocks_list. It parses the file `file` and runs none of its code. The
# top level holds only assignments with <- or = of a name to function(...) or to a
# constant, each name once. The value has the elements of blocks_shape() without
# `elements`.
formatters_shape <- function(file) {
  return(cached_read("formatters", file, function() {
    return(parse_formatters_shape(file))
  }))
}

# The value of formatters_shape(), from the file `file` as it is now.
parse_formatters_shape <- function(file) {
  exprs <- parse_kept(file)
  if (is.null(exprs)) {
    return(parse_fault(file))
  }
  out <- empty_shape()
  lines <- expr_lines(exprs)
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    problem <- NULL
    if (!is_formatters_shape(e) && !is_constant_shape(e, names(out$lines))) {
      problem <- paste0(
        "the top level of ",
        basename(file),
        " holds ",
        cut_code(e),
        ". It MUST hold only assignments of a name to function(...) or to a ",
        "constant, because ",
        source_md5_text("it"),
        ". ",
        constant_text
      )
    } else if (as.character(e[[2]]) %in% names(out$lines)) {
      problem <- paste0(
        as.character(e[[2]]),
        " is assigned more than once. Assign each name once"
      )
    } else {
      name <- as.character(e[[2]])
      out$lines[[name]] <- lines[i]
      out <- add_definition(out, name, e[[3]], attr(exprs, "srcref")[[i]])
    }
    out$line <- c(out$line, rep(lines[i], length(problem)))
    out$problem <- c(out$problem, problem)
  }
  return(out)
}

# The problems of the formatters file `ff` of `path`, as
# blocks_file_problems() gives them. `others` is the other code, without
# the blocks file, and `script` the run script or character(0). The problems are:
# - each fault of formatters_shape().
# - a name that `ff` assigns and a file of `others` assigns too. The checks
#   of the blocks file cover the blocks file.
# - a use of a name of `ff` in a file of `others` or in `script`.
formatters_file_problems <- function(path, ff, others, script) {
  file <- file.path(path, ff)
  if (!file.exists(file)) {
    return(list(where = character(0), problem = character(0)))
  }
  shape <- formatters_shape(file)
  exprs <- parse_kept(file)
  twice <- blocks_redefinitions(path, exprs, expr_lines(exprs), ff, others)
  used <- blocks_names_used(path, ff, c(script, others))
  return(list(
    where = c(
      paste0(ff, ":", shape$line, recycle0 = TRUE),
      twice$where,
      used$where
    ),
    problem = c(shape$problem, twice$problem, used$problem)
  ))
}

# TRUE when the top-level expression `e` of the formatters file assigns
# with <- or = a name other than blocks to function(...).
is_formatters_shape <- function(e) {
  return(
    is_assignment_call(e) &&
      is.symbol(e[[2]]) &&
      !identical(e[[2]], as.name("blocks")) &&
      is_blocks_shape(e)
  )
}

# The problems of the blocks file `bf` of `path`: a list with `where`, each as
# <file>:<line>, and `problem`. `others` are the other files, without the
# formatters file `ff`, and `script` the run script or character(0). The
# problems are:
# - each fault of blocks_shape().
# - without such a fault, the first block whose format names no formatter.
# - a name that `bf` assigns and another file assigns too.
# - a use of a name of `bf` in another file or in `script`.
blocks_file_problems <- function(path, bf, ff, others, script) {
  file <- file.path(path, bf)
  if (!file.exists(file)) {
    return(list(where = character(0), problem = character(0)))
  }
  shape <- blocks_shape(file)
  if (length(shape$line) == 0) {
    shape$problem <- block_formats_problem(
      shape$elements,
      names(formatters_shape(file.path(path, ff))$functions),
      basename(ff)
    )
    shape$line <- rep(blocks_line(file), length(shape$problem))
  }
  exprs <- parse_kept(file)
  twice <- blocks_redefinitions(
    path,
    exprs,
    expr_lines(exprs),
    bf,
    c(ff, others)
  )
  used <- blocks_names_used(path, bf, c(script, ff, others))
  return(list(
    where = c(
      paste0(bf, ":", shape$line, recycle0 = TRUE),
      twice$where,
      used$where
    ),
    problem = c(shape$problem, twice$problem, used$problem)
  ))
}

# The line of the assignment of blocks in the file `file`, which passed
# blocks_shape().
blocks_line <- function(file) {
  found <- top_level_assignments(file)
  return(found$line[found$name == "blocks"])
}

# TRUE when the top-level expression `e` of the blocks file assigns with
# <- or = a name to function(...), or blocks to list(...).
is_blocks_shape <- function(e) {
  if (!is_assignment_call(e) || !is.symbol(e[[2]])) {
    return(FALSE)
  }
  if (!as.character(e[[1]]) %in% c("<-", "=") || !is.call(e[[3]])) {
    return(FALSE)
  }
  want <- if (identical(e[[2]], as.name("blocks"))) "list" else "function"
  return(identical(e[[3]][[1]], as.name(want)))
}

# TRUE when the top-level expression `e` assigns with <- or = a constant to a name
# other than blocks. `known` names what the file assigned before `e`.
is_constant_shape <- function(e, known) {
  return(
    is_assignment_call(e) &&
      !identical(e[[1]], as.name("<<-")) &&
      is.symbol(e[[2]]) &&
      !identical(e[[2]], as.name("blocks")) &&
      is_plain_constant(e[[3]], setdiff(known, "blocks"))
  )
}

# What a constant of blocks.R and formatters.R can hold.
constant_text <- paste0(
  "A constant holds literals, c(), list(), stats::setNames(), arithmetic and ",
  "names that the file assigns before it"
)

# TRUE when the code `x` is a constant of constant_text. `known` as in
# is_constant_shape(). An empty argument is a symbol that is not in `known`.
is_plain_constant <- function(x, known) {
  if (is.symbol(x)) {
    return(as.character(x) %in% known)
  }
  if (!is.call(x)) {
    return(TRUE)
  }
  head <- x[[1]]
  builds <- is.symbol(head) &&
    as.character(head) %in% c("c", "list", constant_arithmetic)
  if (!builds && !identical(head, quote(stats::setNames))) {
    return(FALSE)
  }
  ok <- vapply(as.list(x)[-1], is_plain_constant, logical(1), known = known)
  return(all(ok))
}

# The first line of the code of `e`, cut at 40 characters, in backticks.
cut_code <- function(e) {
  text <- deparse(e, width.cutoff = 60L)[1]
  if (nchar(text) > 40) {
    text <- paste0(substr(text, 1, 40), "...")
  }
  return(paste0("`", text, "`"))
}

# The names that the file `home_file`, with the expressions `exprs` on the
# lines `lines`, assigns at its top level and that a file of `others`
# assigns at its top level too: `where`, the place in `home_file`, and
# `problem`, which names the other place.
blocks_redefinitions <- function(
  path,
  exprs,
  lines,
  home_file,
  others
) {
  out <- list(where = character(0), problem = character(0))
  mine <- vapply(
    exprs,
    function(e) {
      n <- assigned_name(e)
      return(if (is.null(n)) NA_character_ else n)
    },
    character(1)
  )
  # An assignment of blocks in another file has its own check.
  mine[mine %in% "blocks"] <- NA_character_
  for (f in sort(others, method = "radix")) {
    theirs <- top_level_assignments(file.path(path, f))
    for (i in which(mine %in% theirs$name)) {
      at <- theirs$line[match(mine[i], theirs$name)]
      out$where <- c(out$where, paste0(home_file, ":", lines[i]))
      out$problem <- c(
        out$problem,
        paste0(
          mine[i],
          " is assigned here and at ",
          f,
          ":",
          at,
          ". A name of ",
          basename(home_file),
          " MUST NOT be assigned in another file, because ",
          source_md5_text(basename(home_file))
        )
      )
    }
  }
  return(out)
}

# The names that the file `file` assigns at its top level, with the line of
# each: a data.frame with the columns `name` and `line`. None for a file
# that is absent or does not parse.
top_level_assignments <- function(file) {
  exprs <- parse_kept(file)
  if (length(exprs) == 0) {
    return(data.frame(name = character(0), line = integer(0)))
  }
  name <- vapply(
    exprs,
    function(e) {
      n <- assigned_name(e)
      return(if (is.null(n)) NA_character_ else n)
    },
    character(1)
  )
  line <- expr_lines(exprs)
  keep <- !is.na(name)
  return(data.frame(name = name[keep], line = line[keep]))
}

# The uses of the names that `home_file` assigns at its top level, in the
# files `others` of `path` that exist: `where`, each as <file>:<line>, and
# `problem`. A use is a name in the code, and not the name of an argument
# or of an element after `$` or `@`. A file that does not parse gives no
# use.
blocks_names_used <- function(path, home_file, others) {
  out <- list(where = character(0), problem = character(0))
  defined <- blocks_file_names(file.path(path, home_file))
  others <- others[file.exists(file.path(path, others))]
  if (length(defined) == 0) {
    return(out)
  }
  for (f in sort(others, method = "radix")) {
    found <- name_uses(file.path(path, f), defined)
    out$where <- c(out$where, paste0(f, ":", found$line, recycle0 = TRUE))
    out$problem <- c(
      out$problem,
      paste0(
        "uses ",
        found$name,
        ", which ",
        home_file,
        " assigns. ",
        source_md5_text("that file"),
        ", so the run MUST NOT use it. Move ",
        found$name,
        " to another file",
        recycle0 = TRUE
      )
    )
  }
  return(out)
}

# The names that the file `file` assigns at its top level, also blocks.
# None for a file that is absent or does not parse.
blocks_file_names <- function(file) {
  if (!file.exists(file)) {
    return(character(0))
  }
  exprs <- parse_or_null(file)
  return(unique(as.character(unlist(lapply(exprs, assigned_name)))))
}

# The uses of the names `defined` in the file `file`: a data.frame with the
# columns `name` and `line`, in the order of the file. A name after `$` or
# `@` and the name of an argument do not count.
name_uses <- function(file, defined) {
  none <- data.frame(name = character(0), line = integer(0))
  parsed <- parse_kept(file)
  tokens <- if (is.null(parsed)) NULL else utils::getParseData(parsed)
  if (is.null(tokens)) {
    return(none)
  }
  tokens <- tokens[tokens$terminal, , drop = FALSE]
  tokens <- tokens[order(tokens$line1, tokens$col1), , drop = FALSE]
  before <- c("", tokens$token[-nrow(tokens)])
  after <- c(tokens$token[-1], "")
  # The target of an assignment is no use. blocks_list checks an assignment
  # of blocks, and of another name of the blocks file, on its own.
  hit <- tokens$token %in%
    c("SYMBOL", "SYMBOL_FUNCTION_CALL") &
    tokens$text %in% defined &
    !before %in% c("'$'", "'@'") &
    !after %in% c("LEFT_ASSIGN", "EQ_ASSIGN")
  return(data.frame(name = tokens$text[hit], line = tokens$line1[hit]))
}

# The name that the top-level expression `e` assigns with <-, =, <<-, -> or
# ->>, or NULL. For x$a <- 1 and names(x) <- y it is x.
assigned_name <- function(e) {
  if (!is_assignment_call(e)) {
    return(NULL)
  }
  target <- e[[2]]
  while (is.call(target) && length(target) >= 2) {
    target <- target[[2]]
  }
  return(if (is.symbol(target)) as.character(target) else NULL)
}

# TRUE when `e` is a call of <-, = or <<-. R parses -> and ->> as <- and
# <<-.
is_assignment_call <- function(e) {
  return(
    is.call(e) &&
      length(e) == 3 &&
      is.symbol(e[[1]]) &&
      as.character(e[[1]]) %in% c("<-", "=", "<<-")
  )
}

# What is wrong with the elements `elements` of blocks, each a block_element(),
# or NULL. `functions` names the functions that the file assigns before blocks.
# The text names the first element with a fault.
blocks_problem <- function(elements, functions) {
  if (length(elements) == 0) {
    return("blocks is an empty list")
  }
  problem <- blocks_names_problem(names(elements))
  if (!is.null(problem)) {
    return(problem)
  }
  for (name in names(elements)) {
    problem <- block_problem(elements[[name]], functions)
    if (!is.null(problem)) {
      return(paste0(element_text(name), problem))
    }
  }
  return(NULL)
}

# The start of a sentence on the element `name` of blocks.
element_text <- function(name) {
  return(paste0("the element ", encodeString(name, quote = "\""), " of blocks"))
}

# What is wrong with the names `nm` of the elements of blocks, or NULL.
blocks_names_problem <- function(nm) {
  if (is.null(nm) || any(!nzchar(nm))) {
    i <- if (is.null(nm)) 1L else which(!nzchar(nm))[1]
    return(paste0("element ", i, " of blocks has no name"))
  }
  if (anyDuplicated(nm) > 0) {
    return(paste0(
      "the name ",
      encodeString(nm[duplicated(nm)][1], quote = "\""),
      " comes more than once in blocks"
    ))
  }
  return(NULL)
}

# What is wrong with the element `e` of block_element(), as the end of a
# sentence that starts with the element, or NULL. The whole call is literal, so
# it changes no function when it runs. `functions` as in blocks_problem().
block_problem <- function(e, functions) {
  problem <- block_call_problem(e, functions)
  if (is.null(problem)) {
    problem <- block_shown_problem(e, functions)
  }
  if (is.null(problem)) {
    problem <- block_items_problem(block_items(e))
  }
  digits <- e$args[["digits"]]
  if (is.null(problem) && !is.null(digits) && !is_count(digits)) {
    problem <- " has digits that are not one whole number of 1 or more"
  }
  if (is.null(problem)) {
    problem <- parts_code_problem(e$args[["parts"]])
  }
  return(problem)
}

# What is wrong with the format, the figure and the table of the element `e`, as
# block_problem() gives it. block_arguments_problem() is the check of block() too.
block_shown_problem <- function(e, functions) {
  format <- e$args[["format"]]
  if (!is.null(format) && is.null(e$format)) {
    return(" has a format that is not one string")
  }
  figure <- e$args[["figure"]]
  table <- e$args[["table"]]
  if (
    !is_declared(figure, quote(writeit::figure), functions) ||
      !is_declared(table, quote(writeit::table_sheet), functions)
  ) {
    return(paste0(
      " has a figure or a table that is not a call writeit::figure(), ",
      "writeit::table_sheet() or writeit::external() of constants, c() of ",
      "constants, function(...) ",
      "and functions whose name starts with draw_, which the blocks file ",
      "assigns before blocks"
    ))
  }
  if (!is.null(table) && !is_external(table)) {
    problem <- table_name_problem(declared_name(table, table_sheet))
    if (!is.null(problem)) {
      return(paste0(": the name of its table ", problem))
    }
  }
  return(block_arguments_problem(
    e$args[["fn"]],
    format,
    e$args[["digits"]],
    figure,
    table,
    e$args[["parts"]]
  ))
}

# TRUE when the code `x` of a figure or a table is NULL, or a call of
# `declares` whose arguments the text of the blocks file shows in full. So the
# digest of drawn_items() shows each change, and the call changes nothing when
# it runs. A function that it names MUST be drawing code. A call of external()
# declares a figure or a table too, and it takes constants only.
is_declared <- function(x, declares, functions) {
  if (is.null(x)) {
    return(TRUE)
  }
  if (is_external(x)) {
    return(all(vapply(as.list(x)[-1], is_constant, logical(1))))
  }
  if (!is.call(x) || !identical(x[[1]], declares)) {
    return(FALSE)
  }
  drawing <- functions[is_drawing_name(functions)]
  ok <- vapply(
    as.list(x)[-1],
    function(a) return(is_constant(a) || is_own_function(a, drawing)),
    logical(1)
  )
  return(all(ok))
}

# TRUE when the code `x` is a constant, or c() of constants.
is_constant <- function(x) {
  if (!is.call(x)) {
    return(!is.symbol(x))
  }
  return(
    identical(x[[1]], as.name("c")) &&
      all(vapply(as.list(x)[-1], is_constant, logical(1)))
  )
}

# TRUE when the code `x` is function(...), or the name of one of `functions`.
is_own_function <- function(x, functions) {
  if (is.symbol(x)) {
    return(as.character(x) %in% functions)
  }
  return(is.call(x) && identical(x[[1]], as.name("function")))
}

# What is wrong with the first of the elements `elements` whose format names no
# formatter, or NULL. `own` names the functions of the formatters file with the
# basename `file`. A block without a format needs none.
block_formats_problem <- function(elements, own, file) {
  for (name in names(elements)) {
    format <- elements[[name]]$format
    if (!is.null(format) && !format %in% c(own, names(house_formatters()))) {
      return(paste0(
        element_text(name),
        " has the format ",
        format,
        ", which is no house formatter and no function of ",
        file
      ))
    }
  }
  return(NULL)
}

# What is wrong with the call of the element `e` of block_element(), as the
# end of a sentence that starts with the element, or NULL. `functions` are
# the functions that the blocks file assigns before blocks. A function of
# another file or after blocks does not count, because code_md5 would not show
# its change. block_arguments_problem() tells which block needs no fn.
block_call_problem <- function(e, functions) {
  if (!e$is_block) {
    return(" is not a call writeit::block(fn, format, items)")
  }
  if (is.null(e$args)) {
    return(paste0(
      " is a call writeit::block() with an argument that writeit::block() ",
      "does not take"
    ))
  }
  if (is.null(e$args[["fn"]])) {
    return(NULL)
  }
  if (!is_own_function(e$args[["fn"]], functions)) {
    return(paste0(
      " has a fn that is not a function, or the name of a function that ",
      "the blocks file assigns before blocks"
    ))
  }
  return(NULL)
}

# What is wrong with the items `items` of block_items(), NULL when they
# are not literal, as the end of a sentence that starts with the element, or
# NULL. The check of a literal c() is that of block(), items_problem().
block_items_problem <- function(items) {
  if (is.null(items)) {
    return(
      paste0(
        " has items that are not one literal string \"<id>:<item>\", or c() ",
        "of one or more of them"
      )
    )
  }
  problem <- items_problem(items)
  if (!is.null(problem)) {
    return(paste0(": items ", problem))
  }
  return(NULL)
}
