#' The house formatters
#'
#' `house_formatters()` gives the formatters that [txt()] uses when the
#' project gives no formatter of the same name. Each formatter takes the raw
#' value of a block, a data.frame, and returns one string for each row.
#'
#' @details
#' The list holds 5 formatters. Each name is the `format` of a [block()].
#' The examples show the string for one row:
#' - `ci`, of the columns `est`, `lo` and `hi`: `"0.80 (95% CI 0.46 to 1.16)"`.
#' - `p`, of the column `p`: `"p < 0.001"` or `"p = 0.047"`.
#' - `effect`, of the columns `est`, `lo`, `hi`, `p` and an optional `unit`:
#'   `"(0.80 points, 95% CI 0.46 to 1.16, p < 0.001)"`.
#' - `n_pct`, of the columns `n` and `total`: `"1,037 (68.7%)"`.
#' - `mean_sd`, of the columns `mean` and `sd`: `"30.7 (4.8)"`.
#'
#' A numeric column `digits` gives the decimals of each row. The defaults
#' are 2 for `ci` and `effect`, and 1 for `n_pct` and `mean_sd`. A p-value
#' has 3 decimals. The count of `n_pct` has no decimals and a comma as the
#' thousands mark.
#'
#' A negative number starts with the minus sign U+2212. A number that rounds
#' to zero has no sign. A row with an `NA` in a column that the formatter
#' uses gives `NA`. A formatter stops when a column that it needs is absent
#' or not numeric. It also stops when a `digits` value is not a whole number
#' of 0 or more.
#' @return A named list of 5 functions: `ci`, `p`, `effect`, `n_pct` and
#'   `mean_sd`.
#' @examples
#' house_formatters()$ci(data.frame(est = 0.8, lo = -0.0712, hi = 1.16))
#' house_formatters()$n_pct(data.frame(n = 1037, total = 1509))
#' @family blocks
#' @export
house_formatters <- function() {
  return(list(
    ci = format_ci,
    p = format_p_value,
    effect = format_effect,
    n_pct = format_n_pct,
    mean_sd = format_mean_sd
  ))
}

# The name of the file of project formatters beside a blocks file.
formatters_name <- "formatters.R"

# The path of the file of project formatters for the argument
# `formatters_file` of a function of writeit: `formatters_file`, which MUST
# exist, or formatters.R beside `blocks_file` when it is NULL. NULL when
# there is no formatters.R there. The paths are relative to `home`.
formatters_path <- function(formatters_file, blocks_file, home = NULL) {
  at <- function(file) {
    return(if (is.null(home)) file else file.path(home, file))
  }
  if (is.null(formatters_file)) {
    return(file_or_null(at(file.path(dirname(blocks_file), formatters_name))))
  }
  if (!is_nonempty_string(formatters_file)) {
    stop("`formatters_file` must be one string, an R file.", call. = FALSE)
  }
  file <- at(formatters_file)
  if (!utils::file_test("-f", file)) {
    stop("There is no formatters file ", file, ".", call. = FALSE)
  }
  return(file)
}

# The path `file`, or NULL when there is no such file.
file_or_null <- function(file) {
  return(if (utils::file_test("-f", file)) file)
}

# The value of formatters_shape() for the formatters file `file`. NULL is no file,
# and gives the shape of an empty one. Stops with the line on a file with another
# shape than formatters_shape() allows.
formatters_code <- function(file) {
  if (is.null(file)) {
    return(empty_shape())
  }
  shape <- formatters_shape(file)
  if (length(shape$line) > 0) {
    stop(file, ":", shape$line[1], ": ", shape$problem[1], ".", call. = FALSE)
  }
  return(shape)
}

# The functions and the constants of the formatters file `file`, a named list in
# the order of the file. The one reader of that file. Each function finds the
# others and the constants.
formatters_objects <- function(file) {
  shape <- formatters_code(file)
  env <- new.env(parent = globalenv())
  for (name in names(shape$lines)) {
    value <- eval(c(shape$functions, shape$constants)[[name]], env)
    list2env(stats::setNames(list(value), name), envir = env)
  }
  return(mget(as.character(names(shape$lines)), envir = env))
}

# The project formatters of the file `file`: the functions of formatters_objects().
read_formatters <- function(file) {
  return(Filter(is.function, formatters_objects(file)))
}

# The formatter `name`: the function `name` of `formatters`, the value of
# read_formatters(), when it has one, and else the house formatter. Stops on a
# name with no formatter.
find_formatter <- function(
  name,
  formatters = list()
) {
  if (!is_formatter_name(name)) {
    stop("A formatter is named by one string.", call. = FALSE)
  }
  if (name %in% names(formatters)) {
    return(formatters[[name]])
  }
  house <- house_formatters()
  if (name %in% names(house)) {
    return(house[[name]])
  }
  stop(
    "There is no formatter ",
    name,
    ". The house formatters are ",
    paste(names(house), collapse = ", "),
    ". A project formatter is a function in the file `formatters_file`, by ",
    "default formatters.R beside the blocks file.",
    call. = FALSE
  )
}

# The formatted value of the block `name` with the format `format`, for its
# raw value `value`, with the project formatters `formatters`. Stops on a
# raw value that breaks the rule of block(), on a formatter that stops, and
# on a formatted value of the wrong shape. Each error names the block.
format_block <- function(
  name,
  format,
  value,
  formatters = list()
) {
  problem <- raw_value_problem(value)
  if (!is.null(problem)) {
    stop("The block \"", name, "\" ", problem, call. = FALSE)
  }
  fn <- find_formatter(format, formatters)
  out <- tryCatch(fn(value), error = function(e) {
    stop(
      "The formatter ",
      format,
      " of the block \"",
      name,
      "\" failed: ",
      conditionMessage(e),
      call. = FALSE
    )
  })
  # The value of a figure of more than one table is a list, which has no rows.
  rows <- if (is.data.frame(value)) nrow(value)
  if (is.character(out) && identical(length(out), rows)) {
    return(out)
  }
  if (is.data.frame(out)) {
    return(out)
  }
  if (is.null(rows)) {
    stop(
      "The formatter ",
      format,
      " of the block \"",
      name,
      "\" MUST return a data.frame, because the raw value is a list.",
      call. = FALSE
    )
  }
  stop(
    "The formatter ",
    format,
    " of the block \"",
    name,
    "\" MUST return a data.frame, or a character vector with one string ",
    "for each of the ",
    rows,
    " rows of the raw value.",
    call. = FALSE
  )
}

# The numbers `x` with `digits` decimals, one digits for each element or
# one for all, and the minus sign U+2212 for a negative number. A number
# that rounds to zero has no sign. `big` is the thousands mark. NA stays NA.
format_decimals <- function(x, digits, big = "") {
  digits <- rep_len(digits, length(x))
  out <- vapply(
    seq_along(x),
    function(i) {
      if (is.na(x[i]) || is.na(digits[i])) {
        return(NA_character_)
      }
      r <- round(x[i], digits[i])
      if (r == 0) {
        r <- 0
      }
      return(formatC(r, format = "f", digits = digits[i], big.mark = big))
    },
    character(1)
  )
  # intToUtf8() keeps the file ASCII, for R CMD check.
  return(sub("^-", intToUtf8(0x2212L), out))
}

# The numeric column `col` of the raw value `x` of the formatter `name`.
# Stops when it is missing or not numeric.
formatter_column <- function(x, col, name) {
  if (!is.data.frame(x)) {
    stop(
      "the formatter ",
      name,
      " needs a data.frame, not an object of the class ",
      class(x)[1],
      call. = FALSE
    )
  }
  if (!col %in% names(x)) {
    stop(
      "the formatter ",
      name,
      " needs the column ",
      col,
      ", and the value has the columns ",
      paste(names(x), collapse = ", "),
      call. = FALSE
    )
  }
  v <- x[[col]]
  if (!is.numeric(v)) {
    stop(
      "the column ",
      col,
      " of the formatter ",
      name,
      " MUST be numeric",
      call. = FALSE
    )
  }
  return(as.numeric(v))
}

# The decimals of the formatter `name` for each row of `x`: the column
# digits, whole numbers of 0 or more, or `default`.
formatter_digits <- function(x, name, default) {
  if (!"digits" %in% names(x)) {
    return(rep(default, nrow(x)))
  }
  d <- formatter_column(x, "digits", name)
  if (any(!is.na(d) & (d < 0 | d != round(d)))) {
    stop(
      "the column digits of the formatter ",
      name,
      " MUST hold whole numbers of 0 or more",
      call. = FALSE
    )
  }
  return(as.integer(d))
}

# The text of each row of `x` with `est`, `lo` and `hi` as
# "<est> (95% CI <lo> to <hi>)", each with the decimals `digits`.
ci_text <- function(x, name, digits) {
  est <- format_decimals(formatter_column(x, "est", name), digits)
  lo <- format_decimals(formatter_column(x, "lo", name), digits)
  hi <- format_decimals(formatter_column(x, "hi", name), digits)
  out <- paste0(est, " (95% CI ", lo, " to ", hi, ")")
  out[is.na(est) | is.na(lo) | is.na(hi)] <- NA_character_
  return(out)
}

# The house formatter ci: "0.80 (95% CI 0.46 to 1.16)".
format_ci <- function(x) {
  return(ci_text(x, "ci", formatter_digits(x, "ci", 2L)))
}

# The p-values of the column p of `x` as "p < 0.001", or "p = " and 3
# decimals.
p_text <- function(x, name) {
  p <- formatter_column(x, "p", name)
  out <- paste0("p = ", format_decimals(p, 3L))
  out[!is.na(p) & p < 0.001] <- "p < 0.001"
  out[is.na(p)] <- NA_character_
  return(out)
}

# The house formatter p: "p < 0.001" or "p = 0.047".
format_p_value <- function(x) {
  return(p_text(x, "p"))
}

# The house formatter effect: "(0.80 points, 95% CI 0.46 to 1.16, p <
# 0.001)". The optional column unit follows the estimate. An NA or an empty
# unit gives none.
format_effect <- function(x) {
  digits <- formatter_digits(x, "effect", 2L)
  est <- format_decimals(formatter_column(x, "est", "effect"), digits)
  lo <- format_decimals(formatter_column(x, "lo", "effect"), digits)
  hi <- format_decimals(formatter_column(x, "hi", "effect"), digits)
  p <- p_text(x, "effect")
  unit <- rep("", nrow(x))
  if ("unit" %in% names(x)) {
    u <- x[["unit"]]
    if (!is.character(u) && !is.factor(u)) {
      stop(
        "the column unit of the formatter effect MUST be text",
        call. = FALSE
      )
    }
    u <- as.character(u)
    has <- !is.na(u) & nzchar(u)
    unit[has] <- paste0(" ", u[has])
  }
  out <- paste0("(", est, unit, ", 95% CI ", lo, " to ", hi, ", ", p, ")")
  out[is.na(est) | is.na(lo) | is.na(hi) | is.na(p)] <- NA_character_
  return(out)
}

# The house formatter n_pct: "1,037 (68.7%)", the count n with the
# thousands mark, and 100 n / total.
format_n_pct <- function(x) {
  digits <- formatter_digits(x, "n_pct", 1L)
  n <- formatter_column(x, "n", "n_pct")
  total <- formatter_column(x, "total", "n_pct")
  count <- format_decimals(n, 0L, big = ",")
  pct <- format_decimals(100 * n / total, digits)
  out <- paste0(count, " (", pct, "%)")
  out[is.na(count) | is.na(pct)] <- NA_character_
  return(out)
}

# The house formatter mean_sd: "30.7 (4.8)".
format_mean_sd <- function(x) {
  digits <- formatter_digits(x, "mean_sd", 1L)
  m <- format_decimals(formatter_column(x, "mean", "mean_sd"), digits)
  s <- format_decimals(formatter_column(x, "sd", "mean_sd"), digits)
  out <- paste0(m, " (", s, ")")
  out[is.na(m) | is.na(s)] <- NA_character_
  return(out)
}
