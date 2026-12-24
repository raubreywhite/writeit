# The argument `parts` of block(): the counts of an exhaustive category add up to their
# total. block() and the check of blocks.R read the declaration, and make_blocks() checks
# the value.

# The fields of `parts`, and those that it needs.
parts_fields <- c("n", "total", "by", "part", "levels")
parts_needed <- c("n", "total")

# What is wrong with the argument `parts` of block(), as the end of a sentence that starts
# with "`parts`", or NULL.
parts_problem <- function(parts) {
  problem <- parts_shape_problem(parts)
  if (!is.null(problem)) {
    return(problem)
  }
  return(c(parts_columns_problem(parts), parts_levels_problem(parts))[1])
}

# parts_problem() for the list itself and the names of its fields.
parts_shape_problem <- function(parts) {
  if (!is.list(parts) || is.object(parts) || !is_named(parts)) {
    return(
      "must be a list with names, such as list(n = \"n\", total = \"total\")"
    )
  }
  unknown <- setdiff(names(parts), parts_fields)
  if (length(unknown) > 0) {
    return(paste0(
      "has the field ",
      unknown[1],
      ", and its fields are ",
      paste(parts_fields, collapse = ", ")
    ))
  }
  if (anyDuplicated(names(parts)) > 0) {
    return("must have each field once")
  }
  lost <- setdiff(parts_needed, names(parts))
  if (length(lost) > 0) {
    return(paste0("needs the field ", lost[1], ", the name of a column"))
  }
  return(NULL)
}

# parts_problem() for the fields that name columns.
parts_columns_problem <- function(parts) {
  for (field in intersect(c("n", "total", "part"), names(parts))) {
    if (!is_nonempty_string(parts[[field]])) {
      return(paste0("must have one name of a column in the field ", field))
    }
  }
  if ("by" %in% names(parts) && !is_name_vector(parts[["by"]])) {
    return("must have one or more names of columns in the field by")
  }
  return(NULL)
}

# parts_problem() for the fields `levels` and `part`, which need each other.
parts_levels_problem <- function(parts) {
  if (("levels" %in% names(parts)) != ("part" %in% names(parts))) {
    return(paste(
      "must have both levels and part, or neither: part is the column that",
      "holds the names of levels"
    ))
  }
  levels <- parts[["levels"]]
  if (!"levels" %in% names(parts) || is_name_vector(levels)) {
    return(NULL)
  }
  if (!is_levels_list(levels)) {
    return(paste(
      "must have in the field levels the names of the parts, or a list of them",
      "with a name for each group, each name once"
    ))
  }
  if (is.null(parts[["by"]])) {
    return(
      "has a list in the field levels, and no field by that gives its names"
    )
  }
  return(NULL)
}

# TRUE when `x` is a list of vectors of is_name_vector(), each with a name of its own.
is_levels_list <- function(x) {
  return(
    is.list(x) &&
      is_named(x) &&
      anyDuplicated(names(x)) == 0 &&
      all(vapply(x, is_name_vector, logical(1)))
  )
}

# TRUE when `x` is a character vector without names that holds one or more texts, each
# once, and none of them NA or empty.
is_name_vector <- function(x) {
  if (!is.character(x) || !is.null(attributes(x)) || length(x) == 0) {
    return(FALSE)
  }
  return(!anyNA(x) && all(nzchar(x)) && anyDuplicated(x) == 0)
}

# What is wrong with the code `code` of the argument `parts` in blocks.R, as the end of a
# sentence that starts with the element, or NULL. The code holds constants, c() and list()
# only, so it can run here.
parts_code_problem <- function(code) {
  if (is.null(code)) {
    return(NULL)
  }
  if (!is_list_constant(code)) {
    return(" has parts that are not a list() of constants and c() of constants")
  }
  problem <- parts_problem(eval(code, baseenv()))
  if (is.null(problem)) {
    return(NULL)
  }
  return(paste0(": parts ", problem))
}

# TRUE when the code `x` is a call list() of constants, of c() of constants and of such
# calls.
is_list_constant <- function(x) {
  return(
    is.call(x) &&
      identical(x[[1]], as.name("list")) &&
      all(vapply(
        as.list(x)[-1],
        function(a) return(is_constant(a) || is_list_constant(a)),
        logical(1)
      ))
  )
}

# What is wrong with the counts of the value `value` under the declaration `parts`, as the
# end of a sentence that starts with the block, or NULL. The text names the first group
# with a fault.
parts_value_problem <- function(value, parts) {
  if (!is.data.frame(value)) {
    return("has parts, and returned a list. Only a data.frame can have parts")
  }
  value <- as.data.frame(value)
  problem <- counts_problem(value, parts)
  if (!is.null(problem)) {
    return(problem)
  }
  groups <- parts_groups(value, parts[["by"]])
  for (rows in split(seq_len(nrow(value)), match(groups, unique(groups)))) {
    problem <- c(
      parts_absent_problem(value, parts, rows),
      parts_sum_problem(value, parts, rows)
    )
    if (length(problem) > 0) {
      return(paste0(
        "has parts that are not complete",
        if (nzchar(groups[rows[1]])) paste(" in the group", groups[rows[1]]),
        ": ",
        problem[1]
      ))
    }
  }
  return(parts_lost_group_problem(value, parts))
}

# What is wrong with the columns of `value` that `parts` names, or NULL.
counts_problem <- function(value, parts) {
  columns <- unlist(parts[c("n", "total", "by", "part")], use.names = FALSE)
  for (col in columns) {
    if (sum(names(value) == col) != 1) {
      return(paste0(
        "has parts that name the column ",
        col,
        ", and its value has ",
        sum(names(value) == col),
        " columns with this name"
      ))
    }
  }
  if (nrow(value) == 0) {
    return("has parts, and its value has no row, so there is no part to add up")
  }
  return(c(
    count_column_problem(value[[parts[["n"]]]], parts[["n"]]),
    count_column_problem(value[[parts[["total"]]]], parts[["total"]])
  )[1])
}

# The group of each row of `value`, as a text such as `sex = "Men"`. Without `by`, all rows
# are one group, "".
parts_groups <- function(value, by) {
  if (is.null(by)) {
    return(rep("", nrow(value)))
  }
  each <- lapply(by, function(col) {
    return(paste(
      col,
      "=",
      encodeString(as.character(value[[col]]), quote = "\"")
    ))
  })
  return(do.call(paste, c(each, sep = ", ")))
}

# What is wrong with the column `x` of counts with the name `col`, or NULL. A masked or a
# missing count is never 0, because the sum would then hide it.
count_column_problem <- function(x, col) {
  plain <- is.numeric(x) && !is.object(x)
  text <- as.character(x)
  bad <- if (plain) {
    !is.finite(x) | x < 0 | x != round(x)
  } else {
    is.na(text) | !grepl("^[0-9]+$", text)
  }
  bad[is.na(bad)] <- TRUE
  if (!any(bad)) {
    if (plain) {
      return(NULL)
    }
    return(paste0(
      "has parts, and its column ",
      col,
      " holds text or another class, not numbers. Return the counts as numbers"
    ))
  }
  row <- which(bad)[1]
  return(paste0(
    "has parts, and its column ",
    col,
    " has ",
    if (is.na(text[row])) "NA" else encodeString(text[row], quote = "\""),
    " in row ",
    row,
    ", which is no count. A masked or a missing count is not 0, so the parts ",
    "cannot be added up. Give the whole number, or leave out parts"
  ))
}

# The parts of `levels` that the rows `rows` of `value` do not have, as a text, or NULL.
parts_absent_problem <- function(value, parts, rows) {
  wanted <- parts[["levels"]]
  if (is.list(wanted)) {
    group <- as.character(value[[parts[["by"]][1]]][rows[1]])
    wanted <- if (!is.na(group)) wanted[[group]]
  }
  absent <- setdiff(wanted, as.character(value[[parts[["part"]]]][rows]))
  if (length(absent) == 0) {
    return(NULL)
  }
  return(paste0(
    "the column ",
    parts[["part"]],
    " has no ",
    names_text(absent),
    ". Give a part without persons the count 0"
  ))
}

# What is wrong with the sum of the rows `rows` of `value`, or NULL.
parts_sum_problem <- function(value, parts, rows) {
  total <- unique(as.double(value[[parts[["total"]]]][rows]))
  if (length(total) > 1) {
    return(paste0(
      "the column ",
      parts[["total"]],
      " has more than one total, ",
      paste(number_text(total), collapse = " and ")
    ))
  }
  added <- sum(as.double(value[[parts[["n"]]]][rows]))
  if (added == total) {
    return(NULL)
  }
  return(paste0(
    "the sum of ",
    parts[["n"]],
    " is ",
    number_text(added),
    ", and ",
    parts[["total"]],
    " is ",
    number_text(total)
  ))
}

# A group that a list in `levels` names and no row of `value` has, as a text, or NULL.
parts_lost_group_problem <- function(value, parts) {
  if (!is.list(parts[["levels"]])) {
    return(NULL)
  }
  by <- parts[["by"]][1]
  lost <- setdiff(names(parts[["levels"]]), as.character(value[[by]]))
  if (length(lost) == 0) {
    return(NULL)
  }
  return(paste0(
    "has parts that are not complete: the column ",
    by,
    " has no group ",
    names_text(lost)
  ))
}
