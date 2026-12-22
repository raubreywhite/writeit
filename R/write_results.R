#' Write a results file with its manifest
#'
#' `write_results()` adds a manifest to a results object and writes the
#' object to `path` with `qs2::qs_save()`. It writes no file when the object
#' with its manifest gives a FAIL in [check_results()].
#'
#' @param x The results object: a list that is not a data.frame and has no
#'   element `manifest`.
#' @param path The path of the results file.
#' @param version The version label of the run, for example `"v01"`.
#' @param source_md5 A named character vector of the md5 of each source file
#'   of the run. Each name is the path of a file.
#' @param data_files `NULL`, or a data.frame with the columns `file`, `size`
#'   and `mtime`, or those and `md5`. With `NULL`, the manifest has no
#'   element `data_files`.
#' @param packages A named character vector of package versions. The default
#'   gives the version of each package that this R session loaded.
#' @param manifest_extra A named list of more manifest fields, for example
#'   `n_rows_data`. Each name is not empty, comes once, and is not a core
#'   name.
#' @details
#' The manifest is a list with these elements, in this order:
#' 1. `writer`: `list(package = "writeit", version = <the installed version
#'    of writeit>)`.
#' 2. `r_version`: `R.version.string`.
#' 3. `packages`.
#' 4. `run_date`: the date of the run, as `"YYYY-MM-DD"`.
#' 5. `version`.
#' 6. `source_md5`.
#' 7. `data_files`, only when it is not `NULL`.
#' 8. The elements of `manifest_extra`, in their order.
#'
#' The first 7 names are the core names. `manifest_extra` MUST NOT use one.
#' An empty `manifest_extra` adds no element.
#'
#' `write_results()` stops before it writes when one of these is true:
#' - `x` is not a list, or is a data.frame.
#' - `x` holds an element `manifest`.
#' - `manifest_extra` is not a list with a unique, non-empty name for each
#'   element.
#' - `manifest_extra` uses a core name.
#' - [check_results()] gives a FAIL on `x` with its manifest. The message
#'   gives the rule and the detail of each FAIL.
#'
#' The function creates the folder of `path` when it is missing. It writes to
#' a temporary file in that folder and then
#' renames that file to `path`. When the rename fails, it removes the
#' temporary file and stops.
#' @return `path`, invisibly.
#' @examples
#' path <- tempfile(fileext = ".qs2")
#' x <- list(estimates = data.frame(term = "x", estimate = 1.2))
#' write_results(
#'   x,
#'   path,
#'   version = "v01",
#'   source_md5 = c(run.R = "fedcba9876543210fedcba9876543210"),
#'   manifest_extra = list(n_rows_data = 100L)
#' )
#' names(qs2::qs_read(path)$manifest)
#' unlink(path)
#' @family results
#' @export
write_results <- function(
  x,
  path,
  version,
  source_md5,
  data_files = NULL,
  packages = session_packages(),
  manifest_extra = list()
) {
  if (!is.list(x) || is.data.frame(x)) {
    stop("x MUST be a list and not a data.frame.", call. = FALSE)
  }
  if ("manifest" %in% names(x)) {
    stop(
      "x MUST NOT hold an element `manifest`. write_results() adds it.",
      call. = FALSE
    )
  }
  if (!is_named_list(manifest_extra)) {
    stop(
      "manifest_extra MUST be a list with a unique, non-empty name for each element.",
      call. = FALSE
    )
  }
  reused <- intersect(names(manifest_extra), manifest_core)
  if (length(reused) > 0) {
    stop(
      "manifest_extra MUST NOT use a core name of the manifest: ",
      paste(reused, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  manifest <- list(
    writer = list(
      package = "writeit",
      version = as.character(utils::packageVersion("writeit"))
    ),
    r_version = R.version.string,
    packages = packages,
    run_date = as.character(Sys.Date()),
    version = version,
    source_md5 = source_md5
  )
  if (!is.null(data_files)) {
    manifest$data_files <- data_files
  }
  manifest <- c(manifest, manifest_extra)
  x$manifest <- manifest

  found <- check_results(x)
  failed <- found[found$status == "FAIL", , drop = FALSE]
  if (nrow(failed) > 0) {
    stop(
      "x fails check_results(), so write_results() wrote no file:\n",
      paste0("- ", failed$rule, ": ", failed$detail, collapse = "\n"),
      call. = FALSE
    )
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(
    pattern = paste0(".", basename(path), "-"),
    tmpdir = dirname(path),
    fileext = ".tmp"
  )
  on.exit(
    if (file.exists(tmp)) {
      unlink(tmp, expand = FALSE)
    },
    add = TRUE
  )
  qs2::qs_save(x, tmp)
  if (!rename_file(tmp, path)) {
    stop(
      "write_results() could not rename ",
      tmp,
      " to ",
      path,
      ".",
      call. = FALSE
    )
  }
  return(invisible(path))
}

# The core names of the manifest. manifest_extra adds the others.
manifest_core <- c(
  "writer",
  "r_version",
  "packages",
  "run_date",
  "version",
  "source_md5",
  "data_files"
)

# file.rename(from, to). A test mocks it to make the rename fail.
rename_file <- function(from, to) {
  return(file.rename(from, to))
}

# TRUE when `x` is a list, not a data.frame, whose elements each have a
# unique name that is not empty. An empty list is TRUE.
is_named_list <- function(x) {
  if (!is.list(x) || is.data.frame(x)) {
    return(FALSE)
  }
  if (length(x) == 0) {
    return(TRUE)
  }
  nms <- names(x)
  return(
    !is.null(nms) && !anyNA(nms) && all(nms != "") && !anyDuplicated(nms)
  )
}

# The version of each package that this R session loaded or attached,
# without the base packages, as a named character vector sorted by name.
# It loads qs2 first, because qs2 writes the results file.
session_packages <- function() {
  loadNamespace("qs2")
  attached <- sub("^package:", "", grep("^package:", search(), value = TRUE))
  pkgs <- union(loadedNamespaces(), attached)
  base <- rownames(utils::installed.packages(
    lib.loc = .Library,
    priority = "base"
  ))
  pkgs <- setdiff(pkgs, base)
  versions <- vapply(
    pkgs,
    function(p) return(as.character(getNamespaceVersion(p))),
    character(1)
  )
  return(versions[order(names(versions))])
}
