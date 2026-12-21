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
# - only `blocks_file` assigns `blocks`, at its top level, and it assigns
#   it once.
# - the value is a call of list() in which each element has a name of its
#   own, and each element is a call `block_call` whose fn is a function,
#   whose format names a formatter and whose items is a literal c() of
#   "<id>:<item>" strings.
# - no other code and no `script` uses a name that `blocks_file` assigns
#   at its top level.
# - `formatters_file` holds only assignments of a name to function(...),
#   no other code assigns one of its names, and no code other than
#   `blocks_file` uses one of them.
# One FAIL row for each problem, with the file as the path. A `blocks_file`
# that is absent gives one FAIL row when handover_needs() gives a need of
# it, the values file `blocks_values` or the newest draft folder. With no
# need and no other problem it gives one SKIP row. An assignment of blocks
# in another file still fails. `script` is "" for no script, and it is
# never among the other code, so each use in it gives one finding.
# `others` holds glob templates with {version}; a file of files$code that
# one matches is other code. An empty `others` makes all of files$code
# other code. Without a label, the rule checks only that a draft has its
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
  block_call = "writeit::block",
  others = character(0),
  blocks_values = "results/{version}/blocks.qs2",
  drafts = "manuscript/built/*",
  draft_pattern = "^(v[0-9]{3})_m[0-9]{2}$",
  messages = writeit_messages()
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
    return(static_rows_of(path, code, x, str2lang(block_call), messages))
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
static_rows_of <- function(path, code, x, fn, messages) {
  if (length(x$others) > 0) {
    keep <- paste0("^(", paste(glob_regex(x$others), collapse = "|"), ")$")
    code <- code[grepl(keep, code)]
  }
  found <- blocks_static_problems(
    path,
    code,
    x$blocks,
    x$formatters,
    x$script,
    fn,
    messages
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

# The text of the element source_md5_out of `messages`, with {file}
# replaced by `file`.
source_md5_text <- function(messages, file) {
  return(gsub(
    "{file}",
    file,
    message_text(messages, "source_md5_out"),
    fixed = TRUE
  ))
}

# The problems of blocks_list: `where`, each as <file>:<line>, and
# `problem`, the text of each. `code` is files$code; `bf`, `ff` and
# `script` are the filled templates; `fn` is the code of block_call.
blocks_static_problems <- function(path, code, bf, ff, script, fn, messages) {
  others <- setdiff(code, c(bf, ff, script))
  found <- blocks_assignments(
    path,
    sort(unique(c(bf, ff, others)), method = "radix")
  )
  where <- character(0)
  problem <- character(0)
  outside <- !startsWith(found$where, paste0(bf, ":"))
  where <- c(where, found$where[outside])
  problem <- c(
    problem,
    rep(
      paste0(
        "blocks is assigned here. Assign it in ",
        bf,
        " only, because ",
        source_md5_text(messages, "that file")
      ),
      sum(outside)
    )
  )
  inside <- found$where[!outside]
  if (length(inside) > 1) {
    where <- c(where, inside[1])
    problem <- c(
      problem,
      paste0(
        "blocks is assigned ",
        length(inside),
        " times, at ",
        paste(inside, collapse = ", "),
        ". Assign it once"
      )
    )
  } else if (length(inside) == 1) {
    bad <- blocks_problem(
      found$values[!outside][[1]],
      found$functions,
      formatter_names_of(path, ff, c(bf, others)),
      fn,
      messages
    )
    if (!is.null(bad)) {
      where <- c(where, inside)
      problem <- c(problem, bad)
    }
  }
  script <- script[nzchar(script)]
  found <- blocks_file_problems(path, bf, c(ff, others), script, messages)
  where <- c(where, found$where)
  problem <- c(problem, found$problem)
  found <- formatters_file_problems(path, ff, others, script, messages)
  where <- c(where, found$where)
  problem <- c(problem, found$problem)
  return(list(where = where, problem = problem))
}

# The expressions of the file `file` with their source references, or NULL
# when it is absent or does not parse.
parse_kept <- function(file) {
  if (!utils::file_test("-f", file)) {
    return(NULL)
  }
  return(tryCatch(
    parse(file, keep.source = TRUE),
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

# The top-level assignments of blocks in the files `files` of `path`, in
# that order: `where`, each as <file>:<line>, `values`, the expression
# that each assigns, and `functions`, the names of the functions of the
# top-level assignments of those files. A file that is absent or does not
# parse gives nothing.
blocks_assignments <- function(path, files) {
  out <- list(where = character(0), values = list(), functions = character(0))
  for (f in files) {
    exprs <- parse_kept(file.path(path, f))
    lines <- expr_lines(exprs)
    for (i in seq_along(exprs)) {
      e <- exprs[[i]]
      if (is_function_assignment(e)) {
        out$functions <- c(out$functions, as.character(e[[2]]))
      }
      if (is_assignment_to(e, "blocks")) {
        out$where <- c(out$where, paste0(f, ":", lines[i]))
        out$values <- c(out$values, list(e[[3]]))
      }
    }
  }
  return(out)
}

# TRUE when `e` assigns with <-, = or <<- a name to function(...).
is_function_assignment <- function(e) {
  if (!is.call(e) || length(e) != 3 || !is.symbol(e[[1]])) {
    return(FALSE)
  }
  if (!as.character(e[[1]]) %in% c("<-", "=", "<<-") || !is.symbol(e[[2]])) {
    return(FALSE)
  }
  value <- e[[3]]
  return(is.call(value) && identical(value[[1]], as.name("function")))
}

# The names of the formatters, for the element checks of blocks_problem():
# `file`, the basename of `ff`, `own`, the names that `ff` assigns at its
# top level,
# and `elsewhere`, the names that a file of `others` assigns at its top
# level.
formatter_names_of <- function(path, ff, others) {
  elsewhere <- unlist(lapply(others, function(f) {
    return(top_level_assignments(file.path(path, f))$name)
  }))
  return(list(
    file = basename(ff),
    own = blocks_file_names(file.path(path, ff)),
    elsewhere = unique(c(character(0), elsewhere))
  ))
}

# The problems of the formatters file `ff` of `path`, as
# blocks_file_problems() gives them. `others` is the other code, without
# the blocks file, and `script` the run script or character(0). The problems are:
# - a top-level expression other than an assignment with <- or = of a name
#   to function(...).
# - a name that `ff` assigns and a file of `others` assigns too. The checks
#   of the blocks file cover the blocks file.
# - a use of a name of `ff` in a file of `others` or in `script`.
formatters_file_problems <- function(path, ff, others, script, messages) {
  out <- list(where = character(0), problem = character(0), parsed = TRUE)
  file <- file.path(path, ff)
  if (!file.exists(file)) {
    return(out)
  }
  exprs <- parse_kept(file)
  if (is.null(exprs)) {
    out$parsed <- FALSE
    return(out)
  }
  lines <- expr_lines(exprs)
  for (i in seq_along(exprs)) {
    if (!is_formatters_shape(exprs[[i]])) {
      out$where <- c(out$where, paste0(ff, ":", lines[i]))
      out$problem <- c(
        out$problem,
        paste0(
          "the top level of ",
          basename(ff),
          " holds ",
          cut_code(exprs[[i]]),
          ". It MUST hold only assignments of a name to function(...), ",
          "because ",
          source_md5_text(messages, "it")
        )
      )
    }
  }
  twice <- blocks_redefinitions(path, exprs, lines, ff, others, messages)
  used <- blocks_names_used(path, ff, c(script, others), messages)
  out$where <- c(out$where, twice$where, used$where)
  out$problem <- c(out$problem, twice$problem, used$problem)
  return(out)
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

# The problems of the blocks file `bf` of `path` that let it change the
# results: a list with `where`, each as <file>:<line>, `problem`, and
# `parsed`, FALSE when `bf` exists and does not parse. `others` are the
# other files and `script` the run script or character(0). The problems
# are:
# - a top-level expression other than an assignment with <- or = of a name
#   to function(...), or of blocks to list(...).
# - a name that `bf` assigns and a file of `others` assigns too.
# - a use of a name of `bf` in a file of `others` or in `script`.
blocks_file_problems <- function(path, bf, others, script, messages) {
  out <- list(where = character(0), problem = character(0), parsed = TRUE)
  file <- file.path(path, bf)
  if (!file.exists(file)) {
    return(out)
  }
  exprs <- parse_kept(file)
  if (is.null(exprs)) {
    out$parsed <- FALSE
    return(out)
  }
  lines <- expr_lines(exprs)
  for (i in seq_along(exprs)) {
    if (!is_blocks_shape(exprs[[i]])) {
      out$where <- c(out$where, paste0(bf, ":", lines[i]))
      out$problem <- c(
        out$problem,
        paste0(
          "the top level of ",
          basename(bf),
          " holds ",
          cut_code(exprs[[i]]),
          ". It MUST hold only assignments of a name to function(...), and ",
          "blocks <- list(...), because ",
          source_md5_text(messages, "it")
        )
      )
    }
  }
  twice <- blocks_redefinitions(path, exprs, lines, bf, others, messages)
  used <- blocks_names_used(path, bf, c(script, others), messages)
  out$where <- c(out$where, twice$where, used$where)
  out$problem <- c(out$problem, twice$problem, used$problem)
  return(out)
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
  others,
  messages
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
          source_md5_text(messages, basename(home_file))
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
blocks_names_used <- function(path, home_file, others, messages) {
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
        source_md5_text(messages, "that file"),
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

# What is wrong with the value `value` of blocks, or NULL. `functions`
# names the functions of the top-level assignments of the files,
# `formatters` is the value of formatter_names_of() and `fn` the code of
# block_call. Each element MUST pass block_problem().
blocks_problem <- function(value, functions, formatters, fn, messages) {
  if (!is.call(value) || !identical(value[[1]], as.name("list"))) {
    return(paste(
      "blocks MUST be list(...), one function of results for each place in",
      "the manuscript"
    ))
  }
  parts <- as.list(value)[-1]
  if (length(parts) == 0) {
    return("blocks is an empty list")
  }
  nm <- names(parts)
  problem <- blocks_names_problem(nm)
  if (!is.null(problem)) {
    return(problem)
  }
  for (i in seq_along(parts)) {
    bad <- block_problem(parts[[i]], nm[i], functions, formatters, fn, messages)
    if (!is.null(bad)) {
      return(bad)
    }
  }
  return(NULL)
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

# What is wrong with the element `x` with the name `name` of the list of
# blocks, or NULL. It MUST be a call of `fn` whose arguments match
# block(). Its fn is a function, or the name of one of the functions
# `functions`. Its format is one string: the name of a function of the
# formatters file, or of a house formatter that no other file assigns, see
# formatter_names_of() for `formatters`. Its items is absent or a literal
# c() of "<id>:<item>" strings, as block() checks them.
block_problem <- function(x, name, functions, formatters, fn, messages) {
  head <- paste0("the element ", encodeString(name, quote = "\""), " of blocks")
  e <- block_element(x, fn)
  problem <- block_call_problem(e, functions, fn, messages)
  if (is.null(problem)) {
    problem <- block_format_problem(e$format, formatters)
  }
  if (is.null(problem)) {
    problem <- block_items_problem(block_items(e))
  }
  if (is.null(problem)) {
    return(NULL)
  }
  return(paste0(head, problem))
}

# What is wrong with the call of the element `e` of block_element(), as the
# end of a sentence that starts with the element, or NULL. `functions` are
# the functions of the files and `fn` the code of block_call. The element
# block_needed of `messages` says why each block needs the call.
block_call_problem <- function(e, functions, fn, messages) {
  call_text <- deparse(fn)
  if (!e$is_block) {
    return(paste0(
      " is not a call ",
      call_text,
      "(fn, format, items). ",
      message_text(messages, "block_needed")
    ))
  }
  if (is.null(e$args) || !"fn" %in% names(e$args)) {
    return(paste0(
      " is a call ",
      call_text,
      "() without fn, or with an argument that ",
      call_text,
      "() does not take"
    ))
  }
  value <- e$args[["fn"]]
  is_fn <- is.call(value) && identical(value[[1]], as.name("function"))
  if (!is_fn && !(is.symbol(value) && as.character(value) %in% functions)) {
    return(paste0(
      " has a fn that is not a function, or the name of a function that ",
      "the code assigns"
    ))
  }
  return(NULL)
}

# What is wrong with the format `format` of block_element(), NULL when it is
# not one string, as the end of a sentence that starts with the element, or
# NULL. `formatters` is the value of formatter_names_of().
block_format_problem <- function(format, formatters) {
  if (is.null(format)) {
    return(" has a format that is not one string")
  }
  if (format %in% formatters$elsewhere) {
    return(paste0(
      " has the format ",
      format,
      ", which a file other than ",
      formatters$file,
      " assigns. A project formatter MUST be in ",
      formatters$file,
      " only"
    ))
  }
  if (!format %in% c(formatters$own, names(house_formatters()))) {
    return(paste0(
      " has the format ",
      format,
      ", which is no house formatter and no function of ",
      formatters$file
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
      " has items that are not a literal c(\"<id>:<item>\", ...) of strings"
    )
  }
  problem <- items_problem(items)
  if (!is.null(problem)) {
    return(paste0(": items ", problem))
  }
  return(NULL)
}
