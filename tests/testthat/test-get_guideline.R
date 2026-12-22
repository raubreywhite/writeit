# get_guideline(). The tests read a local folder as the site and use no
# network, except the last one.

site_strobe <- c(
  "# The head of the file.",
  "id: strobe",
  "title: STROBE",
  "version: \"2007\"",
  "items:",
  "  - item: \"1a\"",
  "    section: Methods",
  "    topic: Setting",
  "    kind: prose",
  "    text: \"Describe the study’s setting\""
)

site_index_lines <- function(id, title, about, md5) {
  return(c(
    paste0("- id: ", id),
    paste0("  title: ", title),
    paste0("  about: ", about),
    "  version: \"2007\"",
    "  licence: CC BY",
    paste0("  file: ", id, ".yml"),
    paste0("  md5: \"", md5, "\"")
  ))
}

# Writes `lines` to `file` as UTF-8 bytes.
write_site_file <- function(file, lines) {
  return(writeBin(
    charToRaw(enc2utf8(paste0(lines, "\n", collapse = ""))),
    file
  ))
}

# A site with the checklists strobe and agrema, as a list of its folder and
# its address.
local_site <- function(env = parent.frame()) {
  folder <- withr::local_tempdir(.local_envir = env)
  write_site_file(file.path(folder, "strobe.yml"), site_strobe)
  write_site_file(
    file.path(folder, "agrema.yml"),
    sub("STROBE", "AGReMA", sub("id: strobe", "id: agrema", site_strobe))
  )
  md5 <- unname(tools::md5sum(file.path(folder, c("strobe.yml", "agrema.yml"))))
  write_site_file(
    file.path(folder, "index.yml"),
    c(
      "# The list.",
      site_index_lines("strobe", "STROBE", "Cohort studies", md5[1]),
      site_index_lines("agrema", "AGReMA", "Mediation analyses", md5[2])
    )
  )
  path <- normalizePath(folder, winslash = "/")
  url <- paste0(if (startsWith(path, "/")) "file://" else "file:///", path)
  return(list(folder = folder, url = url))
}

get_from <- function(site, name = NULL, home, overwrite = FALSE) {
  return(suppressMessages(get_guideline_from(site$url, name, home, overwrite)))
}

# Each file and folder of `home`, hidden ones too.
all_files <- function(home) {
  return(list.files(
    home,
    all.files = TRUE,
    recursive = TRUE,
    include.dirs = TRUE,
    no.. = TRUE
  ))
}

test_that("get_guideline() without a name prints the list, returns it invisibly and writes no file", {
  site <- local_site()
  home <- withr::local_tempdir()
  local_mocked_bindings(guideline_site = site$url)
  lines <- capture.output(x <- withVisible(get_guideline(home = home)))
  expect_identical(
    lines,
    c("strobe  STROBE: Cohort studies", "agrema  AGReMA: Mediation analyses")
  )
  expect_false(x$visible)
  expect_identical(
    x$value,
    data.frame(
      id = c("strobe", "agrema"),
      title = c("STROBE", "AGReMA"),
      about = c("Cohort studies", "Mediation analyses"),
      version = "2007",
      licence = "CC BY",
      file = c("strobe.yml", "agrema.yml"),
      md5 = unname(tools::md5sum(
        file.path(site$folder, c("strobe.yml", "agrema.yml"))
      ))
    )
  )
  expect_identical(all_files(home), character(0))
})

test_that("get_guideline() writes the bytes of each named file and says so", {
  site <- local_site()
  home <- withr::local_tempdir()
  local_mocked_bindings(guideline_site = site$url)
  said <- capture_messages(
    x <- withVisible(get_guideline(c("strobe", "agrema", "strobe"), home))
  )
  to <- file.path(home, "guidelines", c("strobe.yml", "agrema.yml"))
  expect_identical(x, list(value = to, visible = FALSE))
  expect_identical(
    said,
    paste0(
      "Wrote ",
      to,
      " (",
      c("STROBE", "AGReMA"),
      ", version 2007, licence CC BY)\n"
    )
  )
  expect_identical(
    unname(tools::md5sum(to)),
    unname(tools::md5sum(file.path(site$folder, basename(to))))
  )
  # No part of a download stays, hidden or not.
  expect_setequal(
    all_files(home),
    c("guidelines", "guidelines/agrema.yml", "guidelines/strobe.yml")
  )
})

test_that("an unknown name stops with the list, and the known name beside it is not written", {
  site <- local_site()
  home <- withr::local_tempdir()
  expect_error_full(
    get_from(site, c("strobe", "consort"), home),
    paste0(
      "There is no checklist \"consort\". These are available:\n",
      "strobe  STROBE: Cohort studies\n",
      "agrema  AGReMA: Mediation analyses"
    )
  )
  expect_identical(all_files(home), character(0))
})

test_that("a file with other bytes stops without overwrite = TRUE, and nothing is written", {
  site <- local_site()
  home <- withr::local_tempdir()
  dir.create(file.path(home, "guidelines"))
  own <- file.path(home, "guidelines", "strobe.yml")
  writeLines("mine", own)
  expect_error_full(
    get_from(site, c("agrema", "strobe"), home),
    paste0(
      "These files are there already and differ from those of the site: ",
      own,
      ". To replace them, and lose each change in them, give ",
      "`overwrite = TRUE`."
    )
  )
  expect_identical(readLines(own), "mine")
  expect_identical(all_files(home), c("guidelines", "guidelines/strobe.yml"))
  get_from(site, "strobe", home, overwrite = TRUE)
  expect_identical(
    unname(tools::md5sum(own)),
    unname(tools::md5sum(file.path(site$folder, "strobe.yml")))
  )
})

test_that("a file with the same bytes is there already, and is not written again", {
  site <- local_site()
  home <- withr::local_tempdir()
  to <- get_from(site, "strobe", home)
  Sys.setFileTime(to, as.POSIXct("2020-01-01", tz = "UTC"))
  before <- file.mtime(to)
  expect_identical(
    capture_messages(get_guideline_from(site$url, "strobe", home, FALSE)),
    paste0(
      "This file is there already: ",
      to,
      " (STROBE, version 2007, licence CC BY)\n"
    )
  )
  expect_identical(file.mtime(to), before)
})

test_that("a failed download stops with one message and writes nothing", {
  site <- local_site()
  home <- withr::local_tempdir()
  unlink(file.path(site$folder, "agrema.yml"))
  err <- expect_no_warning(
    expect_error(get_from(site, c("strobe", "agrema"), home))
  )
  start <- paste0("Cannot download ", site$url, "/agrema.yml: ")
  expect_true(startsWith(conditionMessage(err), start))
  expect_match(conditionMessage(err), "\\. No file was written\\.$")
  expect_identical(all_files(home), character(0))
  unlink(file.path(site$folder, "index.yml"))
  err <- expect_no_warning(expect_error(get_from(site, NULL, home)))
  start <- paste0("Cannot download ", site$url, "/index.yml: ")
  expect_true(startsWith(conditionMessage(err), start))
})

test_that("a download with a warning or a status other than 0 stops, with the last warning as the reason", {
  to <- withr::local_tempfile()
  local_mocked_bindings(
    download.file = function(...) {
      warning("downloaded length 10 != reported length 20")
      return(0L)
    },
    .package = "utils"
  )
  expect_error_full(
    download_guideline("http://localhost/a.yml", to),
    paste0(
      "Cannot download http://localhost/a.yml: downloaded length 10 != ",
      "reported length 20. No file was written."
    )
  )
  # The conditions of download.file() for a status 404.
  local_mocked_bindings(
    download.file = function(...) {
      warning("downloaded length 0 != reported length 335")
      warning("cannot open URL 'x':\n HTTP status was '404 Not Found'")
      stop("cannot open URL 'x'")
    },
    .package = "utils"
  )
  expect_error_full(
    download_guideline("http://localhost/a.yml", to),
    paste0(
      "Cannot download http://localhost/a.yml: cannot open URL 'x': HTTP ",
      "status was '404 Not Found'. No file was written."
    )
  )
  local_mocked_bindings(
    download.file = function(...) return(1L),
    .package = "utils"
  )
  expect_error_full(
    download_guideline("http://localhost/a.yml", to),
    paste0(
      "Cannot download http://localhost/a.yml: the download gave the status 1. ",
      "No file was written."
    )
  )
})

error_page <- c(
  "<!DOCTYPE html>",
  "<html><body>",
  "Not found",
  "</body></html>"
)

test_that("a page in place of a checklist or of the list stops and writes nothing", {
  site <- local_site()
  home <- withr::local_tempdir()
  write_site_file(file.path(site$folder, "agrema.yml"), error_page)
  expect_error_full(
    get_from(site, c("strobe", "agrema"), home),
    paste0(
      site$url,
      "/agrema.yml is not a valid checklist file: it is not a YAML map with ",
      "the keys id, title and items. No file was written."
    )
  )
  write_site_file(file.path(site$folder, "index.yml"), error_page)
  expect_error_full(
    get_from(site, "strobe", home),
    paste0(
      site$url,
      "/index.yml is not a list of checklists. No file was written."
    )
  )
  expect_identical(all_files(home), character(0))
})

test_that("a checklist file that breaks the schema, or has another id, stops and writes nothing", {
  site <- local_site()
  home <- withr::local_tempdir()
  file <- file.path(site$folder, "strobe.yml")
  write_site_file(file, sub("kind: prose", "kind: maybe", site_strobe))
  expect_error_full(
    get_from(site, "strobe", home),
    paste0(
      site$url,
      "/strobe.yml is not a valid checklist file: item 1a: the kind maybe is ",
      "not result, prose or author. No file was written."
    )
  )
  write_site_file(file, sub("id: strobe", "id: record", site_strobe))
  expect_error_full(
    get_from(site, "strobe", home),
    paste0(
      site$url,
      "/strobe.yml is not a valid checklist file: its id is record and not ",
      "strobe. No file was written."
    )
  )
  expect_identical(all_files(home), character(0))
})

test_that("a valid checklist with another md5 than that of the list stops and writes nothing", {
  site <- local_site()
  home <- withr::local_tempdir()
  file <- file.path(site$folder, "agrema.yml")
  item <- sub("1a", "1b", site_strobe[6:10])
  whole <- sub("id: strobe", "id: agrema", c(site_strobe, item))
  write_site_file(file, whole)
  index <- file.path(site$folder, "index.yml")
  lines <- readLines(index)
  lines[length(lines)] <- paste0("  md5: \"", tools::md5sum(file), "\"")
  write_site_file(index, lines)
  # The file is cut off after its first item, and is a valid checklist.
  write_site_file(file, whole[1:10])
  expect_error_full(
    get_from(site, c("strobe", "agrema"), home),
    paste0(
      site$url,
      "/agrema.yml is not the file that index.yml names: its md5 differs. ",
      "No file was written. Try again in some minutes."
    )
  )
  expect_identical(all_files(home), character(0))
  write_site_file(file, whole)
  get_from(site, "agrema", home)
  expect_identical(read_guidelines(home)$item, c("1a", "1b"))
})

test_that("a file that another process writes during the call stays without overwrite = TRUE", {
  site <- local_site()
  home <- withr::local_tempdir()
  to <- file.path(home, "guidelines", c("strobe.yml", "agrema.yml"))
  # The other process writes the second file after the first look.
  local_mocked_bindings(
    stop_if_guideline_differs = function(files, overwrite) {
      dir.create(dirname(to[2]), showWarnings = FALSE)
      writeLines("theirs", to[2])
    }
  )
  err <- expect_error(get_from(site, c("strobe", "agrema"), home))
  expect_identical(readLines(to[2]), "theirs")
  expect_identical(
    conditionMessage(err),
    paste0(
      to[2],
      " came to be during this call, and it stays. To replace it, give ",
      "`overwrite = TRUE`."
    )
  )
  expect_setequal(
    all_files(home),
    c("guidelines", "guidelines/strobe.yml", "guidelines/agrema.yml")
  )
  get_from(site, "agrema", home, overwrite = TRUE)
  expect_identical(
    unname(tools::md5sum(to[2])),
    unname(tools::md5sum(file.path(site$folder, "agrema.yml")))
  )
})

test_that("a list with an entry without a key, or with a path as id or file, is no list", {
  ok <- list(
    id = "a",
    title = "A",
    about = "B",
    version = "1",
    licence = "CC BY",
    file = "a.yml",
    md5 = strrep("0a", 16)
  )
  expect_true(is_guideline_index(list(ok)))
  expect_false(is_guideline_index(list()))
  expect_false(is_guideline_index(ok))
  expect_false(is_guideline_index(list(ok, ok[-5])))
  expect_false(is_guideline_index(list(utils::modifyList(
    ok,
    list(id = "../a")
  ))))
  expect_false(is_guideline_index(list(utils::modifyList(
    ok,
    list(file = "../a.yml")
  ))))
  expect_false(is_guideline_index(list(utils::modifyList(
    ok,
    list(md5 = "0a")
  ))))
})

test_that("a file that cannot be written stops, and no part of it stays", {
  home <- withr::local_tempdir()
  from <- withr::local_tempfile(lines = "a")
  # A folder with a file in it has the name of the file.
  to <- file.path(home, "guidelines", "strobe.yml")
  dir.create(to, recursive = TRUE)
  writeLines("b", file.path(to, "b"))
  expect_error_full(
    write_guideline(from, to, TRUE),
    paste0("Cannot write ", to, ".")
  )
  expect_error_full(
    get_from(local_site(), "strobe", home, overwrite = TRUE),
    paste0("Cannot write ", to, ".")
  )
  expect_setequal(
    all_files(home),
    c("guidelines", "guidelines/strobe.yml", "guidelines/strobe.yml/b")
  )
})

test_that("get_guideline() stops on a bad argument before a download", {
  local_mocked_bindings(
    download_guideline = function(...) stop("a download")
  )
  home <- withr::local_tempdir()
  for (name in list(character(0), NA_character_, 1)) {
    expect_error_full(
      get_guideline(name, home),
      "`name` must be NULL or the ids of one or more checklists."
    )
  }
  expect_error_full(
    get_guideline("strobe", file.path(home, "none")),
    "`home` must be the path of one existing folder."
  )
  expect_error_full(
    get_guideline("strobe", home, overwrite = NA),
    "`overwrite` must be TRUE or FALSE."
  )
})

test_that("only R/get_guideline.R downloads", {
  ns <- asNamespace("writeit")
  uses <- Filter(
    function(f) {
      return(
        is.function(ns[[f]]) && "download.file" %in% all.names(body(ns[[f]]))
      )
    },
    ls(ns, all.names = TRUE)
  )
  calls <- Filter(
    function(f) {
      return(
        is.function(ns[[f]]) &&
          "get_guideline_from" %in% all.names(body(ns[[f]]))
      )
    },
    ls(ns, all.names = TRUE)
  )
  expect_identical(uses, "download_guideline")
  expect_identical(calls, "get_guideline")
})

test_that("a project with a downloaded file passes guidelines_valid, and make_checklists() writes its checklist", {
  site <- local_site()
  project <- whole_project(freeze = FALSE)
  get_from(site, "strobe", project$home)
  expect_identical(
    read_guidelines(project$home)[, c("id", "item", "text")],
    data.frame(
      id = c("guide", "strobe"),
      item = "1a",
      text = c("Give the estimate", "Describe the study’s setting")
    )
  )
  found <- path_findings(project$home)
  expect_identical(found$status[found$rule == "guidelines_valid"], "PASS")
  build_path_draft(project$home)
  expect_true(file.exists(
    file.path(project$home, path_draft, "resources", "checklist_strobe.md")
  ))
})

test_that("each checklist of the site is valid", {
  skip_on_cran()
  tmp <- withr::local_tempdir()
  index <- tryCatch(
    read_guideline_index(guideline_site, tmp),
    error = function(e) {
      if (startsWith(conditionMessage(e), "Cannot download")) {
        skip("the site is not reachable")
      }
      stop(e)
    }
  )
  home <- withr::local_tempdir()
  suppressMessages(get_guideline(index$id, home))
  expect_setequal(unique(read_guidelines(home)$id), index$id)
})
