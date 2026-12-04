#' The texts that name a function in a message
#'
#' `writeit_messages()` gives the texts that writeit puts in a message or a
#' finding when it names a program, a function or a file. A package that
#' calls writeit passes its own list, so that each message names that
#' package.
#'
#' @return A named list of 15 strings:
#' - `program`: the program that writes the results file.
#' - `writer`: the function that writes the results file.
#' - `block`: the function that declares a block.
#' - `make_blocks`: the function that makes the values of the blocks.
#' - `read_blocks`: the function that reads the values of the blocks.
#' - `formatters_file`: the file that holds the project formatters.
#' - `make_checklists`: the function that writes the checklists of a draft.
#' - `render_built`: the function that renders a draft.
#' - `copy_outputs`: the function that copies the output files into a draft.
#' - `source_md5_out`: why a file of the blocks or the formatters MUST NOT
#'   change the results. Its `{file}` is the file.
#' - `block_needed`: why each block MUST be a call of the block function.
#' - `check_all`: the function that checks a project, in the errors about
#'   the config file.
#' - `check_help`: the help topic of that function, in the error about a
#'   missing config file.
#' - `guidelines_help`: the help topic of the checklist schema, in the fix
#'   of the rule guidelines_valid.
#' - `rules_help`: the help topic of the rules, in the fix of the rule
#'   display_numbering.
#' @examples
#' writeit_messages()$writer
#' @family results
#' @export
writeit_messages <- function() {
  return(list(
    program = "writeit",
    writer = "writeit::write_results()",
    block = "writeit::block()",
    make_blocks = "writeit::make_blocks()",
    read_blocks = "writeit::read_blocks()",
    formatters_file = "the file of project formatters",
    make_checklists = "writeit::make_checklists()",
    render_built = "writeit::render_built()",
    copy_outputs = "writeit::copy_outputs()",
    source_md5_out = "manifest$source_md5 leaves {file} out",
    block_needed = "The rule blocks_list needs it for each block",
    check_all = "writeit::check_all()",
    check_help = "?writeit::check_all",
    guidelines_help = "?writeit::read_guidelines",
    rules_help = "?writeit::writeit_rules"
  ))
}

# The text `name` of the list `messages`. When `messages` gives no string for
# `name`, it is the text of writeit_messages(), so a check never stops on a
# bad list.
message_text <- function(messages, name) {
  text <- if (is.list(messages)) messages[[name]] else NULL
  if (is_one_string(text)) {
    return(text)
  }
  return(writeit_messages()[[name]])
}
