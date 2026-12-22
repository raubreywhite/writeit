#' Check a list of blocks
#'
#' `check_blocks()` checks the object `blocks` of a blocks file on 2 rules.
#' It reports each rule as PASS, FAIL or SKIP, and it does not print or stop.
#'
#' @param blocks The object `blocks` of a blocks file.
#' @details
#' The 2 rules, in the order of the rows:
#' - `blocks_list`: `blocks` is a list with 1 or more elements. Each element
#'   has a name that is not `NA` and not empty, and no name is there twice.
#'   `NULL` gives FAIL. The detail names each fault.
#' - `block_class`: each element is of the class `writeit_block`, which
#'   [block()] gives. The detail names each element that is not. The rule
#'   gives SKIP when `blocks` is not a list with 1 or more elements.
#'
#' A detail names an element by its name, or as `element <i>` when its name
#' is `NA` or empty.
#' @return A data.frame with 2 rows, one for each rule, and the columns
#'   `rule`, `status` and `detail`. `status` is `"PASS"`, `"FAIL"` or
#'   `"SKIP"`.
#' @examples
#' blocks <- list(
#'   estimates = block(function(results) return(results$estimates), "ci"),
#'   counts = function(results) return(results$counts)
#' )
#' check_blocks(blocks)
#' @family blocks
#' @export
check_blocks <- function(blocks) {
  return(rbind(rule_blocks_list(blocks), rule_block_class(blocks)))
}

# The rule blocks_list of check_blocks().
rule_blocks_list <- function(blocks) {
  rule <- "blocks_list"
  if (is.null(blocks)) {
    return(result_row(rule, "blocks is NULL, so there is no block", ""))
  }
  if (!is.list(blocks) || length(blocks) == 0) {
    return(result_row(
      rule,
      "blocks MUST be a list with 1 or more elements",
      ""
    ))
  }
  return(result_row(
    rule,
    blocks_name_failures(names(blocks), length(blocks)),
    paste0(
      "blocks is a list of ",
      length(blocks),
      " blocks, each with a name of its own"
    )
  ))
}

# The faults of the names `nm` of a list of `n` blocks.
blocks_name_failures <- function(nm, n) {
  if (is.null(nm)) {
    return("blocks has no names. Give each element a name")
  }
  failures <- character(0)
  empty <- is.na(nm) | !nzchar(nm)
  if (any(empty)) {
    failures <- c(
      failures,
      paste0(
        "these elements of blocks have an NA or an empty name: ",
        paste0("element ", seq_len(n)[empty], collapse = ", ")
      )
    )
  }
  twice <- unique(nm[!empty & duplicated(nm)])
  if (length(twice) > 0) {
    failures <- c(
      failures,
      paste0(
        "these names of blocks are there more than once: ",
        paste(twice, collapse = ", ")
      )
    )
  }
  return(failures)
}

# The rule block_class of check_blocks().
rule_block_class <- function(blocks) {
  rule <- "block_class"
  if (!is.list(blocks) || length(blocks) == 0) {
    return(skip_row(
      rule,
      "blocks is not a list with 1 or more elements, so no block to check"
    ))
  }
  plain <- !vapply(blocks, inherits, logical(1), what = "writeit_block")
  failures <- character(0)
  if (any(plain)) {
    failures <- paste0(
      "these elements of blocks are not of the class writeit_block: ",
      paste(block_labels(blocks)[plain], collapse = ", "),
      ". Declare each block with writeit::block()"
    )
  }
  return(result_row(
    rule,
    failures,
    paste0(
      "each of the ",
      length(blocks),
      " blocks is of the class writeit_block"
    )
  ))
}

# The label of each element of `blocks`: its name, or "element <i>" when the
# name is NA or empty.
block_labels <- function(blocks) {
  nm <- names(blocks)
  if (is.null(nm)) {
    nm <- rep("", length(blocks))
  }
  empty <- is.na(nm) | !nzchar(nm)
  nm[empty] <- paste0("element ", seq_along(blocks)[empty])
  return(nm)
}
