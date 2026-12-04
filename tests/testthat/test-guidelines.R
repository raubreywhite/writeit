# read_guidelines() and the schema checks of a checklist file. Most cases
# are those of the guideline tests of pbn 2026.12.20, with their inputs.

# A project folder in a temporary folder.
local_home <- function(env = parent.frame()) {
  return(withr::local_tempdir(.local_envir = env))
}

# Writes the lines `lines` to the file `rel` of `home`, with its folders.
write_lines <- function(home, rel, lines) {
  file <- file.path(home, rel)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file)
  return(invisible(file))
}

# Copies the checklist fixtures `names` into guidelines/ of `home`.
copy_guidelines <- function(home, names = c("strobe", "agrema")) {
  dir.create(file.path(home, "guidelines"), showWarnings = FALSE)
  file.copy(
    test_path("fixtures", "guidelines", paste0(names, ".yml")),
    file.path(home, "guidelines")
  )
  return(invisible(home))
}

# The lines of a small checklist file with the id `id`. `items` holds one
# string per entry, the lines of the entry after "  - ", joined by "\n".
guideline_lines <- function(id, items, top = character(0)) {
  entry <- function(x) {
    parts <- strsplit(x, "\n", fixed = TRUE)[[1]]
    return(c(paste0("  - ", parts[1]), paste0("    ", parts[-1])))
  }
  return(c(
    paste0("id: ", id),
    paste0("title: ", toupper(id)),
    top,
    "items:",
    unlist(lapply(items, entry))
  ))
}

# One valid entry with the item id `item`, the kind `kind` and the extra
# lines `extra`.
entry_text <- function(item, kind = "prose", extra = character(0)) {
  return(paste(
    c(
      paste0("item: \"", item, "\""),
      "section: Methods",
      "topic: Setting",
      paste0("kind: ", kind),
      extra,
      paste0("text: \"Describe item ", item, "\"")
    ),
    collapse = "\n"
  ))
}

# The message of the error of `code`, or "no error" when it gives none.
error_text <- function(code) {
  return(tryCatch(
    {
      force(code)
      "no error"
    },
    error = function(e) return(conditionMessage(e))
  ))
}

test_that("the checklist fixtures are byte copies of the fixtures of pbn", {
  expect_identical(
    unname(tools::md5sum(test_path(
      "fixtures",
      "guidelines",
      c("strobe.yml", "agrema.yml")
    ))),
    c("f410f3f2ea24a2d8c81a58b75634e3d1", "35c61dd4e1bf94246348e69676a02f04")
  )
})

test_that("read_guidelines() gives one row per entry of every file, and design: keeps the entries of that design", {
  home <- local_home()
  expect_identical(
    read_guidelines(home, keys = character(0)),
    empty_guidelines()
  )
  expect_identical(names(empty_guidelines()), guideline_columns)
  copy_guidelines(home)
  g <- read_guidelines(home, keys = character(0))
  expect_identical(
    names(g),
    c(
      "id",
      "item",
      "section",
      "topic",
      "kind",
      "text",
      "designs",
      "file",
      "file_md5"
    )
  )
  expect_true(all(vapply(g, is.character, logical(1))))
  expect_identical(
    as.vector(table(g$id)[c("agrema", "strobe")]),
    c(34L, 41L)
  )
  expect_identical(
    unique(g$file),
    c("guidelines/agrema.yml", "guidelines/strobe.yml")
  )
  expect_identical(
    unique(g$file_md5),
    c("35c61dd4e1bf94246348e69676a02f04", "f410f3f2ea24a2d8c81a58b75634e3d1")
  )
  expect_identical(unique(g$designs[g$id == "agrema"]), "")
  s15 <- g[g$id == "strobe" & g$item == "15", ]
  expect_identical(s15$designs, c("cohort", "case-control", "cross-sectional"))
  expect_identical(
    g$designs[g$id == "strobe" & g$item == "1a"],
    "cohort, case-control, cross-sectional"
  )

  # A project copy with design: cohort keeps 34 of the 41 entries of STROBE:
  # the entries without designs and the entries of cohort.
  strobe <- file.path(home, "guidelines", "strobe.yml")
  lines <- readLines(strobe, encoding = "UTF-8")
  writeLines(append(lines, "design: cohort", after = 6), strobe)
  g <- read_guidelines(home, keys = character(0))
  s <- g[g$id == "strobe", ]
  expect_identical(nrow(s), 34L)
  expect_identical(unique(s$designs), "cohort")
  expect_identical(
    s$text[s$item == "15"],
    "Cohort study—Report numbers of outcome events or summary measures over time"
  )
})

test_that("the default keys give the columns not_applicable and reported_in, NA for an entry without them", {
  home <- local_home()
  expect_identical(
    names(read_guidelines(home)),
    c(guideline_columns, "not_applicable", "reported_in")
  )
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines(
      "mini",
      c(
        entry_text("1", extra = "not_applicable: \"no protocol\""),
        entry_text("2", extra = "reported_in: \"Methods\""),
        entry_text("3")
      )
    )
  )
  g <- read_guidelines(home)
  expect_identical(g$not_applicable, c("no protocol", NA, NA))
  expect_identical(g$reported_in, c(NA, "Methods", NA))
  # The folder is an argument.
  dir.create(file.path(home, "lists"))
  file.rename(
    file.path(home, "guidelines", "mini.yml"),
    file.path(home, "lists", "mini.yml")
  )
  expect_identical(nrow(read_guidelines(home)), 0L)
  expect_identical(
    read_guidelines(home, guidelines = "lists")$file,
    rep("lists/mini.yml", 3)
  )
})

test_that("read_guidelines() stops on a file with kind: maybe, with the message of pbn", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines("mini", c(entry_text("1"), entry_text("2", kind = "maybe")))
  )
  expect_identical(
    error_text(read_guidelines(home, keys = character(0))),
    paste0(
      "These checklist files break the schema of ?check_project:\n",
      "- guidelines/mini.yml: item 2: the kind maybe is not result, prose or author"
    )
  )
})

test_that("with keys = character(0) read_guidelines() stops on the key not_applicable", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/mini.yml",
    c(
      "id: mini",
      "title: MINI",
      "items:",
      "  - item: \"1\"",
      "    section: Results",
      "    topic: Main results",
      "    kind: result",
      "    not_applicable: \"no exposure\"",
      "    text: \"Report item 1\""
    )
  )
  expect_error(
    read_guidelines(home, keys = character(0)),
    paste0(
      "These checklist files break the schema of ?check_project:\n",
      "- guidelines/mini.yml: item 1: the key not_applicable is not a key of an item"
    ),
    fixed = TRUE
  )
  expect_identical(
    read_guidelines(home, keys = "not_applicable")$not_applicable,
    "no exposure"
  )
})

test_that("is_nonempty_string() fails the empty string", {
  expect_true(is_nonempty_string("a"))
  expect_false(is_nonempty_string(""))
  expect_false(is_nonempty_string(NA_character_))
  expect_false(is_nonempty_string(c("a", "b")))
})

# An entry of items with the item id `item`, the kind `kind` and the other
# keys `...`.
schema_entry <- function(item, kind = "result", ...) {
  return(list(
    item = item,
    section = "S",
    topic = "T",
    kind = kind,
    text = "x",
    ...
  ))
}

test_that("guideline_top_problems() lists the problems of the top-level keys in the order of the schema checks", {
  bad <- list(
    id = "Bad_ID",
    extra = 1,
    version = 2,
    citation = NULL,
    designs = list("a", 1),
    design = "z",
    items = list(a = 1)
  )
  expect_identical(
    guideline_top_problems(bad),
    c(
      "the key extra is not a key of the schema",
      "the key title is missing or not one string",
      "the id Bad_ID has a character other than a-z, 0-9 and -",
      "the key citation is present but empty",
      "the key version is not one string",
      "the key designs is not a list of strings",
      "the key design is not one of the key designs",
      "the key items is not a YAML sequence of entries"
    )
  )
  expect_identical(
    guideline_top_problems(list(id = "ok", title = "T", items = list())),
    "the key items is missing or empty"
  )
  ok <- list(
    id = "ok",
    title = "T",
    designs = list("a", "b"),
    design = "a",
    items = list(schema_entry("1"))
  )
  expect_identical(guideline_top_problems(ok), character(0))
})

test_that("guideline_entries() labels each problem of an entry, keeps the valid entries of the design, and finds an item id that comes twice", {
  y <- list(
    id = "ok",
    title = "T",
    designs = list("a", "b"),
    items = list(
      schema_entry("1"),
      schema_entry("2", kind = "maybe", foo = 1),
      "scalar",
      schema_entry("4", designs = list("c")),
      schema_entry("5", designs = NULL),
      schema_entry("6", designs = "b"),
      schema_entry("1"),
      schema_entry("7", designs = list("b"))
    )
  )
  problems <- c(
    "item 2: the key foo is not a key of an item",
    "item 2: the kind maybe is not result, prose or author",
    "entry 3: it is not a YAML map",
    "item 4: the key designs holds a value that the file does not",
    "item 5: the key designs is present but empty",
    "item 6: the key designs is not a list of strings"
  )
  rows <- function(designs) {
    n <- length(designs)
    return(data.frame(
      item = c("1", "1", "7")[seq_len(n)],
      section = rep("S", n),
      topic = rep("T", n),
      kind = rep("result", n),
      text = rep("x", n),
      designs = designs
    ))
  }
  expect_identical(
    guideline_entries(y),
    list(
      problems = c(
        problems,
        "item 1: the item id comes more than once for the design a",
        "item 1: the item id comes more than once for the design b"
      ),
      items = rows(c("a, b", "a, b", "b"))
    )
  )
  y$design <- "a"
  expect_identical(
    guideline_entries(y),
    list(
      problems = c(
        problems,
        "item 1: the item id comes more than once for the design a"
      ),
      items = rows(c("a", "a"))
    )
  )
  none <- guideline_entries(list(
    id = "ok",
    title = "T",
    items = list(schema_entry("1", designs = list("a")))
  ))
  expect_identical(
    none$problems,
    "item 1: it has the key designs, and the file has none"
  )
  expect_identical(nrow(none$items), 0L)
  expect_identical(
    names(none$items),
    c("item", "section", "topic", "kind", "text", "designs")
  )
})

test_that("read_guidelines() stops on a bad keys argument", {
  expect_error(
    read_guidelines(local_home(), keys = c("reported_in", "reported_in")),
    paste0(
      "`keys` must be a character vector of distinct keys out of ",
      "\"not_applicable\" and \"reported_in\"."
    ),
    fixed = TRUE
  )
})
