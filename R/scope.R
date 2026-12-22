# The files that the general rules of checkit read in a project of writeit, and the
# general rules as check_all() runs them.

# The .R files of a manuscript, such as manuscript/blocks.R.
manuscript_code_pattern <- "^manuscript/[^/]+\\.R$"

# The scope of check_all() and check_manuscript(): checkit::default_scope(), and each
# file of manuscript_code_pattern is code too. changelog_code stays "^R/".
writeit_scope <- function(path, ignore = character(0)) {
  scope <- checkit::default_scope(path, ignore)
  more <- scope$entries[grepl(manuscript_code_pattern, scope$entries)]
  more <- more[!dir.exists(file.path(path, more))]
  scope$code <- c(scope$code, more)
  scope$scripts <- c(scope$scripts, more)
  scope$scripts_sorted <- sort(scope$code, method = "radix")
  return(scope)
}

# checkit::general_rules() with the texts `texts`. The rule lower_case_names passes a
# file of the folder `manual` whose name matches `manual_pattern`. These are the
# parameters of draft_names, which asks for the initials of a coauthor in capital
# letters.
project_rules <- function(texts) {
  rules <- checkit::general_rules(texts)
  lower_case <- rules$lower_case_names$fn
  rules$lower_case_names$fn <- function(
    path,
    files,
    manual = "manuscript/manual",
    manual_pattern = "^v[0-9]{3}_m[0-9]{2}_[A-Z]{2,4}[0-9]?(_si)?\\.docx$"
  ) {
    entries <- files$entries
    own <- dirname(entries) == manual &
      grepl(manual_pattern, basename(entries)) &
      !dir.exists(file.path(path, entries))
    files$exempt_paths <- c(files$exempt_paths, entries[own])
    return(lower_case(path, files))
  }
  return(rules)
}
