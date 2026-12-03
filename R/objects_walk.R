# The walk of a results object, and the classes of objects that a results
# object MAY hold.

# The fitted models that allowed_objects fails. Each is a list, so without
# this set the walk would enter it and pass it.
model_classes <- c("lm", "glm", "gam", "merMod", "brmsfit", "coxph", "lavaan")

# The attributes that the walk of the results does not go into. R sets names,
# dim, dimnames, row.names, class, levels, tzone, units and comment, and
# each holds names, sizes or labels. data.table sets .internal.selfref, an
# external pointer to the table itself that holds no code, sorted, the key
# columns, and index, a row order with one entry for each row. Each other
# attribute is walked, for example label and format.spss on a column read
# from an SPSS file.
skipped_attributes <- c(
  "names",
  "dim",
  "dimnames",
  "row.names",
  "class",
  "levels",
  "tzone",
  "units",
  "comment",
  "sorted",
  "index",
  ".internal.selfref"
)

# The advice in the detail of allowed_objects for an object of each class.
# A list of any class is walked, so only a class that is not a list needs
# advice here.
class_advice <- c(
  formula = "save it as text with deparse()"
)

# The advice for an object of the classes `cls`, written as "a/b".
advice_for <- function(cls) {
  cls <- strsplit(cls, "/", fixed = TRUE)[[1]]
  if (any(cls %in% model_classes)) {
    return("save its table of coefficients as a data.frame")
  }
  known <- intersect(cls, names(class_advice))
  if (length(known) > 0) {
    return(unname(class_advice[known[1]]))
  }
  return("convert it to a data.frame or a plain list")
}

# The class of `o`, when no element MAY be `o`. NULL when an element MAY be
# `o`. This checks `o` itself. find_paths() checks what `o` holds.
disallowed_class <- function(o) {
  if (can_hold_code(o) || !is_values(o)) {
    return(paste(class(o), collapse = "/"))
  }
  return(NULL)
}

# TRUE for a function, an environment, an S4 object, an R6 object and a
# fitted model of a known class.
can_hold_code <- function(o) {
  return(
    is.function(o) ||
      is.environment(o) ||
      isS4(o) ||
      inherits(o, c("R6", model_classes))
  )
}

# TRUE for NULL, a data.frame, an atomic vector, and a list of any class.
# The walk goes into the list, so an object inside it can still fail. A
# formula, a call, a name and an external pointer are none of these.
is_values <- function(o) {
  return(is.null(o) || is.data.frame(o) || is.atomic(o) || is.list(o))
}

# Each element of `obj` for which `test` gives a string, named by its path.
# The walk goes into each list, each data.frame and each attribute other than
# skipped_attributes, and it does not go into a match. It also does not go
# into an object that allowed_objects reports, so the model frame of a
# fitted model is not reported again.
find_paths <- function(obj, where, test) {
  hit <- test(obj)
  if (!is.null(hit)) {
    names(hit) <- where
    return(hit)
  }
  if (!is.null(disallowed_class(obj))) {
    return(character(0))
  }
  out <- character(0)
  for (a in setdiff(names(attributes(obj)), skipped_attributes)) {
    out <- c(
      out,
      find_paths(
        attr(obj, a, exact = TRUE),
        paste0("attr(", where, ", \"", a, "\")"),
        test
      )
    )
  }
  if (is.list(obj)) {
    for (i in seq_along(obj)) {
      out <- c(
        out,
        find_paths(.subset2(obj, i), child_path(obj, i, where), test)
      )
    }
  }
  return(out)
}

# The path of the element `i` of `obj`, when `where` is the path of `obj`.
child_path <- function(obj, i, where) {
  nm <- names(obj)
  if (!is.null(nm) && !is.na(nm[i]) && nzchar(nm[i])) {
    return(paste0(where, "$", nm[i]))
  }
  return(paste0(where, "[[", i, "]]"))
}

# The size of `o` when it has one value for each row of the data, for one of
# the row counts `n`: a data.frame with that many rows, an atomic vector of
# that length, or a matrix or an array with a dimension of that size. NULL
# otherwise.
person_size <- function(o, n) {
  if (is.data.frame(o)) {
    if (nrow(o) %in% n) {
      return(paste("a data.frame with", nrow(o), "rows"))
    }
    return(NULL)
  }
  if (!is.atomic(o)) {
    return(NULL)
  }
  d <- dim(o)
  if (!is.null(d) && any(d %in% n)) {
    return(paste("dimensions", paste(d, collapse = "x")))
  }
  if (is.null(d) && length(o) %in% n) {
    return(paste("length", length(o)))
  }
  return(NULL)
}
