# The selection of D4: the newest label of a project, the analysis version
# of a label, and the templates that hold {version} and {analysis}. The
# rules of guideline_rules.R and built_rules.R use them.

# The paths that the glob `pattern` matches in the folder `path`. `path` is
# literal: a wildcard in the name of the folder, such as "study[1]", matches
# itself only.
glob_in <- function(path, pattern) {
  if (.Platform$OS.type != "windows") {
    path <- gsub("\\", "\\\\", path, fixed = TRUE)
  }
  literal <- gsub("([][*?])", "[\\1]", path)
  return(Sys.glob(file.path(literal, pattern)))
}

# The texts `x`, paths or messages, with each path in the project folder `path`
# relative to `path`. The one place that does this: file.path(path, "") ends
# with a slash on Linux and not on Windows, so it is no prefix to remove. A
# longer path that ends with the same letters stays, such as ../ for `path` ".".
relative_to <- function(x, path) {
  path <- sub("[/\\\\]+$", "", path)
  prefix <- paste0("(?<![\\w./\\\\-])\\Q", path, "\\E[/\\\\]+")
  return(gsub(prefix, "", x, perl = TRUE))
}

# The newest label of the project in `path`: the entries that the glob
# `versions` matches, relative to `path`, whose basename matches the regex
# `version_pattern`, give the label of its capture group 1. The newest label
# is the last in radix order. NA_character_ when no entry matches.
newest_label <- function(path, versions, version_pattern) {
  found <- basename(glob_in(path, versions))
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

# The manuscript files of the newest draft (selection group M of the rules
# display_numbering, methods_no_results and limitations_heading), as paths
# relative to `path` from the files of `files$entries`:
# - the manual files: each file in the folder `manual` whose basename
#   matches the regex `manual_pattern`. Its capture group 1 is the draft
#   key. The files whose basename matches `si_pattern` are the SI files.
# - the built files: each file whose path matches the regex `built_md`.
#   Its capture group 1 is the draft key. A checklist file of
#   make_checklists() never counts, and nor does an output copy at the top
#   of the draft (is_output_name()). With `rendered = FALSE` only a file at
#   the top of the draft counts. With `rendered = TRUE` a file
#   resources/<stem>.md counts too, but only when resources/<stem>.qmd
#   exists. The other .md files of resources/ are notes.
# The newest draft key over the two kinds wins, the last in radix order.
# The files of that key come in this order: the manual main files, the
# manual SI files and the built files, each in radix order. character(0)
# when no file matches.
manuscript_files <- function(
  path,
  files,
  manual,
  manual_pattern,
  si_pattern,
  built_md,
  rendered
) {
  entries <- scope_entries(files)
  entries <- entries[!dir.exists(file.path(path, entries))]
  man <- entries[
    dirname(entries) == manual & grepl(manual_pattern, basename(entries))
  ]
  built <- entries[grepl(built_md, entries)]
  in_resources <- basename(dirname(built)) == built_resources
  keep <- !grepl(checklist_file_pattern, basename(built), ignore.case = TRUE) &
    !(!in_resources & is_output_name(basename(built)))
  keep <- keep &
    if (rendered) {
      !in_resources | has_qmd(built, entries)
    } else {
      !in_resources
    }
  built <- built[keep]
  man_key <- sub(manual_pattern, "\\1", basename(man))
  built_key <- sub(built_md, "\\1", built)
  keys <- sort(c(man_key, built_key), method = "radix")
  if (length(keys) == 0) {
    return(character(0))
  }
  newest <- keys[length(keys)]
  man <- man[man_key == newest]
  si <- grepl(si_pattern, basename(man))
  return(c(
    sort(man[!si], method = "radix"),
    sort(man[si], method = "radix"),
    sort(built[built_key == newest], method = "radix")
  ))
}
