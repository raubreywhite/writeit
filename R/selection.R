# The selection of D4: the newest label of a project, the analysis version
# of a label, and the templates that hold {version} and {analysis}. The
# rules of guideline_rules.R and built_rules.R use them.

# The newest label of the project in `path`: the entries that the glob
# `versions` matches, relative to `path`, whose basename matches the regex
# `version_pattern`, give the label of its capture group 1. The newest label
# is the last in radix order. NA_character_ when no entry matches.
newest_label <- function(path, versions, version_pattern) {
  found <- basename(Sys.glob(file.path(path, versions)))
  found <- found[grepl(version_pattern, found)]
  if (length(found) == 0) {
    return(NA_character_)
  }
  labels <- sort(sub(version_pattern, "\\1", found), method = "radix")
  return(labels[length(labels)])
}

# The analysis version of the label `label`: capture group 1 of the regex
# `analysis_pattern`. NA_character_ when `label` is NA or does not match.
analysis_of <- function(label, analysis_pattern) {
  if (is.na(label) || !grepl(analysis_pattern, label)) {
    return(NA_character_)
  }
  return(sub(analysis_pattern, "\\1", label))
}

# The template `x` with each {version} replaced by the label `version`, and
# each {analysis} by `analysis` when `analysis` is not NULL.
fill_template <- function(x, version, analysis = NULL) {
  x <- gsub("{version}", version, x, fixed = TRUE)
  if (!is.null(analysis)) {
    x <- gsub("{analysis}", analysis, x, fixed = TRUE)
  }
  return(x)
}
