#' Check a project against the rules of writeit
#'
#' `check_all()` runs the rules of [writeit_rules()] and the general rules
#' of [checkit::general_rules()] on the project in `home`. It makes one call
#' of [checkit::check_folder()].
#'
#' The rules run in the order of the registry: the rules of stage `"H"`,
#' then those of stage `"M"`, then the general rules. Each rule runs once.
#'
#' The general rules that read code read each `.R` file under `R/`, and each `.R` file
#' in the folder `manuscript`, such as `manuscript/blocks.R`. The rule set sets
#' `except: [manuscript/blocks.R]` for `loc_per_file`, so that file can have any
#' number of lines. `lower_case_names` passes a Word file of `manuscript/manual/`
#' with a name that `draft_names` asks for, such as `v001_m01_AB.docx`. Its
#' parameters `manual` and `manual_pattern` are those of `draft_names`: when you
#' change them, change them for both rules.
#'
#' The config file `config` names the rule set with the key `extends`, such
#' as `extends: writeit_2026_12_22`. The rule sets are the files of the
#' folder `rules` of writeit. The config file MAY change the level and the
#' parameters of a rule, and allow paths, as [checkit::folder_findings()]
#' tells. `check_folder()` prints a line for each finding. In a session that
#' is not interactive, it quits R with status 1 after a FAIL.
#'
#' @param home The top folder of the project.
#' @param config The name of the config file in `home`.
#' @param texts The texts of the general rules, as the argument `texts` of
#'   [checkit::general_rules()].
#' @return Invisibly, the findings: a data.frame with the columns `rule`,
#'   `status`, `path` and `detail`, as [checkit::folder_findings()] gives
#'   them.
#' @examples
#' home <- file.path(tempdir(), "writeit_check_example")
#' dir.create(home)
#' writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
#' found <- check_manuscript(home)
#' table(found$status)
#' unlink(home, recursive = TRUE)
#' @family rules
#' @export
check_all <- function(
  home = ".",
  config = "writeit.yml",
  texts = list()
) {
  return(check_stages(c("H", "M"), home, config, texts))
}

#' Check the manuscript of a project against the rules of writeit
#'
#' `check_manuscript()` is [check_all()] without the rules of stage `"H"`.
#' It runs the rules of stage `"M"` of [writeit_rules()], then the general
#' rules, in one call of [checkit::check_folder()].
#'
#' @inheritParams check_all
#' @return Invisibly, the findings, as [check_all()] gives them.
#' @family rules
#' @export
check_manuscript <- function(
  home = ".",
  config = "writeit.yml",
  texts = list()
) {
  return(check_stages("M", home, config, texts))
}

# The one call of checkit::check_folder() of check_all() and
# check_manuscript(), with the rules of the stages `stage`.
check_stages <- function(stage, home, config, texts) {
  found <- checkit::check_folder(
    home,
    config,
    rules = checkit::compose_rules(
      writeit_rules(stage),
      project_rules(texts)
    ),
    sets = system.file("rules", package = "writeit"),
    scope = writeit_scope,
    set_pattern = writeit_set_pattern,
    messages = check_messages()
  )
  return(invisible(found))
}

# The pattern of the name of a rule set of writeit.
writeit_set_pattern <- "^writeit_([0-9]{4})_([0-9]{2})_([0-9]{2})$"

# The messages of checkit::check_folder() for writeit, with the names of
# checkit::checkit_messages().
check_messages <- function() {
  sets <- sub(
    "\\.yml$",
    "",
    list.files(system.file("rules", package = "writeit"), pattern = "\\.yml$")
  )
  sets <- sort(sets[grepl(writeit_set_pattern, sets)], method = "radix")
  return(list(
    program = "writeit",
    version = as.character(utils::packageVersion("writeit")),
    check_function = "writeit::check_all()",
    help = "?writeit::check_all",
    starter_line = paste0("extends: ", utils::tail(sets, 1))
  ))
}
