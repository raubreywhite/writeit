#' Check a list of blocks
#'
#' `check_blocks()` checks the object `blocks` of a blocks file on 2 rules.
#' It reports each rule as PASS, FAIL or SKIP, and it does not print or stop.
#'
#' @param blocks The object `blocks` of a blocks file.
#' @param block_class The class of a block that [block()] declares. A package
#'   with its own block function passes its own class.
#' @param require_block `TRUE` when each block MUST be of the class
#'   `block_class`. With `FALSE`, a block MAY be a plain function of the
#'   results object.
#' @param messages The texts that name a function in a detail, a named list
#'   as [writeit_messages()] gives. The details use its element `block`.
#' @details
#' The 2 rules, in the order of the rows:
#' - `blocks_list`: `blocks` is a list with 1 or more elements. Each element
#'   has a name that is not `NA` and not empty, and no name is there twice.
#'   Each element is a function or an object of the class `block_class`.
#'   `NULL` gives FAIL. The detail names each fault.
#' - `block_class`: with `require_block = TRUE`, each element is of the
#'   class `block_class`, and the detail names each element that is not.
#'   With `require_block = FALSE`, the rule gives PASS and says that plain
#'   functions are allowed. With `require_block = TRUE`, it gives SKIP when
#'   `blocks` is not a list with 1 or more elements.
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
#' check_blocks(blocks, require_block = FALSE)
#' @family blocks
#' @export
check_blocks <- function(
  blocks,
  block_class = "writeit_block",
  require_block = TRUE,
  messages = writeit_messages()
) {
  return(rbind(
    rule_blocks_list(blocks, block_class),
    rule_block_class(blocks, block_class, require_block, messages)
  ))
}

# The rule blocks_list of check_blocks().
rule_blocks_list <- function(blocks, block_class) {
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
  failures <- c(
    blocks_name_failures(names(blocks), length(blocks)),
    blocks_element_failures(blocks, block_class)
  )
  return(result_row(
    rule,
    failures,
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

# The faults of the elements of `blocks`: each element that is neither a
# function nor of the class `block_class`.
blocks_element_failures <- function(blocks, block_class) {
  ok <- vapply(
    blocks,
    function(b) return(is.function(b) || inherits(b, block_class)),
    logical(1)
  )
  if (all(ok)) {
    return(character(0))
  }
  return(paste0(
    "these elements of blocks are neither a function nor of the class ",
    block_class,
    ": ",
    paste(block_labels(blocks)[!ok], collapse = ", ")
  ))
}

# The rule block_class of check_blocks().
rule_block_class <- function(blocks, block_class, require_block, messages) {
  rule <- "block_class"
  if (!isTRUE(require_block)) {
    return(result_row(
      rule,
      character(0),
      "require_block is FALSE, so plain functions are allowed as blocks"
    ))
  }
  if (!is.list(blocks) || length(blocks) == 0) {
    return(skip_row(
      rule,
      "blocks is not a list with 1 or more elements, so no block to check"
    ))
  }
  plain <- !vapply(blocks, inherits, logical(1), what = block_class)
  failures <- character(0)
  if (any(plain)) {
    failures <- paste0(
      "these elements of blocks are not of the class ",
      block_class,
      ": ",
      paste(block_labels(blocks)[plain], collapse = ", "),
      ". Declare each block with ",
      message_text(messages, "block")
    )
  }
  return(result_row(
    rule,
    failures,
    paste0(
      "each of the ",
      length(blocks),
      " blocks is of the class ",
      block_class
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
