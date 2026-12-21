# The rules guidelines_valid and guidelines_covered. Most cases are those
# of the guideline tests of pbn 2026.12.20, with their inputs, and call the
# rules with the layout of pbn: v01_functions/blocks.R holds the blocks, and
# a block is a call of pbn::block. The details are the raw details of the
# rule function, without the fix that the runner adds.

# A project folder with the folder v01_functions/ and no file in it.
local_home <- function(env = parent.frame()) {
  home <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(home, "v01_functions"))
  return(home)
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

# The layout of pbn, as the parameters of guidelines_covered.
pbn_layout <- list(
  versions = "v*_functions",
  version_pattern = "^(v[0-9]{2})_functions$",
  blocks_file = "{version}_functions/blocks.R",
  block_call = "pbn::block"
)

# The findings of guidelines_valid in `home` with the keys `keys`.
valid_rows <- function(home, keys = character(0)) {
  out <- rule_guidelines_valid(home, list(), keys = keys)
  rownames(out) <- NULL
  return(out)
}

# The findings of guidelines_covered in `home` with the keys `keys` and the
# layout of pbn.
covered_rows <- function(home, keys = character(0)) {
  out <- do.call(
    rule_guidelines_covered,
    c(list(home, list(), keys = keys), pbn_layout)
  )
  rownames(out) <- NULL
  return(out)
}

# The findings of the rule `rule` with the status `status`, on the paths
# `path`, with the details `detail`.
rows <- function(rule, status, path, detail) {
  return(data.frame(
    rule = rep(rule, length(path)),
    status = rep(status, length(path)),
    path = path,
    detail = detail
  ))
}

# No finding of the rule `rule`: the rule passes.
no_rows <- function(rule) {
  return(rows(rule, "FAIL", character(0), character(0)))
}

# The findings of checkit::folder_findings() in `home` for one rule `name`
# at the level `level`, whose function `fn` is fn(path, files). The set of
# the test is in a temporary folder outside `home`.
checkit_findings <- function(home, name, fn, level = "fail") {
  sets <- withr::local_tempdir()
  writeLines(
    c("packages: {stats: 0.0.1}", paste0(name, ": ", level)),
    file.path(sets, "checkit_2026_01_01.yml")
  )
  writeLines("extends: checkit_2026_01_01", file.path(home, "checkit.yml"))
  rules <- list(checkit::rule(fn = fn, pass_detail = "passes", fix = "fix it"))
  names(rules) <- name
  return(checkit::folder_findings(home, rules = rules, sets = sets))
}

# The findings of the runner for guidelines_valid with the keys `keys`.
valid_findings <- function(home, keys = character(0)) {
  fn <- function(path, files) {
    return(rule_guidelines_valid(path, files, keys = keys))
  }
  return(checkit_findings(home, "guidelines_valid", fn))
}

# The findings of the runner for guidelines_covered, at the level warn,
# with the keys `keys` and the layout of pbn.
covered_findings <- function(home, keys = character(0)) {
  fn <- function(path, files) {
    return(do.call(
      rule_guidelines_covered,
      c(list(path, files, keys = keys), pbn_layout)
    ))
  }
  return(checkit_findings(home, "guidelines_covered", fn, level = "warn"))
}

test_that("valid checklist files pass guidelines_valid, and guidelines_covered WARNs each result item without a block", {
  home <- local_home()
  copy_guidelines(home)
  expect_identical(valid_rows(home), no_rows("guidelines_valid"))
  checkit::expect_rule_green("guidelines_valid", valid_findings(home))
  # The project has no blocks.R, so each result item of the two files gives
  # one WARN: 5 of AGReMA and 11 of STROBE. STROBE has 13 result entries,
  # and its item 15 comes 3 times, once per design.
  covered <- covered_rows(home)
  expect_identical(nrow(covered), 16L)
  expect_identical(unique(covered$status), "WARN")
  expect_identical(
    as.vector(table(covered$path)[c(
      "guidelines/agrema.yml",
      "guidelines/strobe.yml"
    )]),
    c(5L, 11L)
  )
  expect_identical(
    covered$detail[1],
    paste0(
      "guidelines/agrema.yml: no block of v01_functions/blocks.R names ",
      "the result item agrema:17 in its items"
    )
  )
})

test_that("a file with kind: maybe fails guidelines_valid", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines("mini", c(entry_text("1"), entry_text("2", kind = "maybe")))
  )
  expect_identical(
    valid_rows(home),
    rows(
      "guidelines_valid",
      "FAIL",
      "guidelines/mini.yml",
      "guidelines/mini.yml: item 2: the kind maybe is not result, prose or author"
    )
  )
  checkit::expect_rule_red("guidelines_valid", valid_findings(home))
})

test_that("guidelines_valid gives one FAIL for each file that breaks the schema, also a file that does not parse", {
  home <- local_home()
  copy_guidelines(home)
  write_lines(home, "guidelines/a_parse.yml", c("id: a", "items: [a"))
  write_lines(
    home,
    "guidelines/b_keys.yml",
    c(
      "id: b",
      "desing: cohort",
      "items:",
      "  - item: \"1\"",
      "    section: Methods",
      "    topic: Setting",
      "    kind: prose"
    )
  )
  write_lines(
    home,
    "guidelines/c_design.yml",
    guideline_lines(
      "c",
      entry_text("1"),
      top = c("designs: [cohort]", "design: case-control")
    )
  )
  write_lines(
    home,
    "guidelines/d_dup.yml",
    guideline_lines("d", c(entry_text("1"), entry_text("1")))
  )
  write_lines(
    home,
    "guidelines/e_dup_design.yml",
    guideline_lines(
      "e",
      c(
        entry_text("15", extra = "designs: [cohort]"),
        entry_text("15", extra = "designs: [cohort, case-control]")
      ),
      top = "designs: [cohort, case-control]"
    )
  )
  write_lines(
    home,
    "guidelines/f_entry.yml",
    c(
      "id: F",
      "title: F",
      "items:",
      "  - item: 2",
      "    section: Methods",
      "    topic: Setting",
      "    kind: prose",
      "    text: x",
      "  - item: \"3\"",
      "    section: Methods",
      "    topic: Setting",
      "    kind: prose",
      "    designs: [cohort]",
      "    text: x",
      "  - just a string"
    )
  )
  write_lines(
    home,
    "guidelines/g_many.yml",
    c(
      "id: g",
      "title: G",
      "items:",
      paste0("  - {item: \"", 1:5, "\", section: M, topic: T, text: x}")
    )
  )
  write_lines(home, "guidelines/h_empty.yml", character(0))
  write_lines(
    home,
    "guidelines/z_copy.yml",
    guideline_lines("strobe", entry_text("1"))
  )
  found <- valid_rows(home)
  paths <- c(
    "guidelines/a_parse.yml",
    "guidelines/b_keys.yml",
    "guidelines/c_design.yml",
    "guidelines/d_dup.yml",
    "guidelines/e_dup_design.yml",
    "guidelines/f_entry.yml",
    "guidelines/g_many.yml",
    "guidelines/h_empty.yml",
    "guidelines/z_copy.yml"
  )
  # The message of the YAML parser is that of the yaml package. The detail
  # is matched in full against the message of the same parser.
  yaml_error <- tryCatch(
    yaml::yaml.load("id: a\nitems: [a"),
    error = function(e) return(conditionMessage(e))
  )
  expect_identical(
    found,
    rows(
      "guidelines_valid",
      "FAIL",
      paths,
      c(
        paste0(
          "guidelines/a_parse.yml: it is not valid YAML: ",
          trimws(gsub("\\s+", " ", yaml_error))
        ),
        paste0(
          "guidelines/b_keys.yml: the key desing is not a key of the schema; ",
          "the key title is missing or not one string; ",
          "item 1: the key text is missing or not one string"
        ),
        "guidelines/c_design.yml: the key design is not one of the key designs",
        "guidelines/d_dup.yml: item 1: the item id comes more than once",
        paste0(
          "guidelines/e_dup_design.yml: item 15: the item id comes more than ",
          "once for the design cohort"
        ),
        paste0(
          "guidelines/f_entry.yml: the id F has a character other than a-z, ",
          "0-9 and -; entry 1: the key item is missing or not one string; ",
          "item 3: it has the key designs, and the file has none; and 1 more"
        ),
        paste0(
          "guidelines/g_many.yml: item 1: the key kind is missing or not one ",
          "string; item 2: the key kind is missing or not one string; item 3: ",
          "the key kind is missing or not one string; and 2 more"
        ),
        "guidelines/h_empty.yml: it is not a YAML map with the keys id, title and items",
        "guidelines/z_copy.yml: the id strobe is also the id of guidelines/strobe.yml"
      )
    )
  )
  checkit::expect_rule_red("guidelines_valid", valid_findings(home))
  # The valid files give no finding, and read_guidelines() stops on the
  # broken files only.
  err <- tryCatch(
    read_guidelines(home, keys = character(0)),
    error = function(e) return(conditionMessage(e))
  )
  expect_identical(
    sub("^- ([^:]+):.*$", "\\1", strsplit(err, "\n")[[1]][-1]),
    paths
  )
})

test_that("designs MUST be a YAML sequence of strings: a scalar string or a map fails, at the top level and in an entry", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/a_top_scalar.yml",
    guideline_lines("a", entry_text("1"), top = "designs: cohort")
  )
  write_lines(
    home,
    "guidelines/b_top_map.yml",
    guideline_lines("b", entry_text("1"), top = "designs: {x: cohort}")
  )
  write_lines(
    home,
    "guidelines/c_entry_scalar.yml",
    guideline_lines(
      "c",
      entry_text("1", extra = "designs: cohort"),
      top = "designs: [cohort]"
    )
  )
  write_lines(
    home,
    "guidelines/d_entry_map.yml",
    guideline_lines(
      "d",
      entry_text("1", extra = "designs: {x: cohort}"),
      top = "designs: [cohort]"
    )
  )
  write_lines(
    home,
    "guidelines/e_sequence.yml",
    guideline_lines(
      "e",
      c(
        entry_text("1", extra = "designs: [cohort]"),
        entry_text("2", extra = "designs:\n  - cohort")
      ),
      top = c("designs:", "  - cohort")
    )
  )
  expect_identical(
    valid_rows(home),
    rows(
      "guidelines_valid",
      "FAIL",
      c(
        "guidelines/a_top_scalar.yml",
        "guidelines/b_top_map.yml",
        "guidelines/c_entry_scalar.yml",
        "guidelines/d_entry_map.yml"
      ),
      c(
        "guidelines/a_top_scalar.yml: the key designs is not a list of strings",
        "guidelines/b_top_map.yml: the key designs is not a list of strings",
        "guidelines/c_entry_scalar.yml: item 1: the key designs is not a list of strings",
        "guidelines/d_entry_map.yml: item 1: the key designs is not a list of strings"
      )
    )
  )
})

test_that("items MUST be a YAML sequence: a map of entries fails with one message", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/a_map.yml",
    c("id: a", "title: A", "items: {a: b}")
  )
  write_lines(
    home,
    "guidelines/b_entries.yml",
    c(
      "id: b",
      "title: B",
      "items:",
      "  one:",
      "    item: \"1\"",
      "    section: Methods",
      "    topic: Setting",
      "    kind: prose",
      "    text: x"
    )
  )
  expect_identical(
    valid_rows(home),
    rows(
      "guidelines_valid",
      "FAIL",
      c("guidelines/a_map.yml", "guidelines/b_entries.yml"),
      c(
        "guidelines/a_map.yml: the key items is not a YAML sequence of entries",
        "guidelines/b_entries.yml: the key items is not a YAML sequence of entries"
      )
    )
  )
})

test_that("an optional key that is there with no value fails: version: null, source: and citation: ~", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/a_empty.yml",
    guideline_lines(
      "a",
      entry_text("1"),
      top = c("version: null", "source:", "citation: ~")
    )
  )
  write_lines(
    home,
    "guidelines/b_designs.yml",
    guideline_lines(
      "b",
      entry_text("1", extra = "designs: ~"),
      top = c("designs:", "design:")
    )
  )
  expect_identical(
    valid_rows(home),
    rows(
      "guidelines_valid",
      "FAIL",
      c("guidelines/a_empty.yml", "guidelines/b_designs.yml"),
      c(
        paste0(
          "guidelines/a_empty.yml: the key version is present but empty; ",
          "the key source is present but empty; the key citation is ",
          "present but empty"
        ),
        paste0(
          "guidelines/b_designs.yml: the key designs is present but empty; ",
          "the key design is present but empty; item 1: the key designs is ",
          "present but empty"
        )
      )
    )
  )
})

test_that("an item id MAY come twice when design: keeps one of the two", {
  home <- local_home()
  write_lines(
    home,
    "guidelines/e.yml",
    guideline_lines(
      "e",
      c(
        entry_text("15", extra = "designs: [cohort]"),
        entry_text("15", extra = "designs: [case-control]"),
        entry_text("15", extra = "designs: [case-control]")
      ),
      top = c("designs: [cohort, case-control]", "design: cohort")
    )
  )
  expect_identical(valid_rows(home), no_rows("guidelines_valid"))
  expect_identical(read_guidelines(home, keys = character(0))$designs, "cohort")
})

test_that("guidelines_valid fails an empty title", {
  home <- local_home()
  lines <- guideline_lines("e", entry_text("1"))
  lines[2] <- "title: \"\""
  write_lines(home, "guidelines/e.yml", lines)
  expect_identical(
    valid_rows(home),
    rows(
      "guidelines_valid",
      "FAIL",
      "guidelines/e.yml",
      "guidelines/e.yml: the key title is missing or not one string"
    )
  )
})

# The checklist guidelines/mini.yml with the result items 1 and 2 and the
# prose item 3, and v01_functions/blocks.R with one block whose items are
# the strings `items`.
write_mini_coverage <- function(home, items) {
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines(
      "mini",
      c(
        entry_text("1", kind = "result"),
        entry_text("2", kind = "result"),
        entry_text("3", kind = "prose")
      )
    )
  )
  write_lines(
    home,
    "v01_functions/blocks.R",
    c(
      "blocks <- list(",
      "  \"Effect\" = pbn::block(",
      "    function(results) results$effect,",
      "    format = \"ci\",",
      paste0(
        "    items = c(",
        paste0("\"", items, "\"", collapse = ", "),
        ")"
      ),
      "  )",
      ")"
    )
  )
  return(invisible(home))
}

test_that("a result item that no block names gives a WARN guidelines_covered, and a prose item never does", {
  home <- local_home()
  write_mini_coverage(home, "mini:1")
  expect_identical(
    covered_rows(home),
    rows(
      "guidelines_covered",
      "WARN",
      "guidelines/mini.yml",
      paste0(
        "guidelines/mini.yml: no block of v01_functions/blocks.R names ",
        "the result item mini:2 in its items"
      )
    )
  )
  checkit::expect_rule_red(
    "guidelines_covered",
    covered_findings(home),
    level = "warn"
  )
  write_mini_coverage(home, c("mini:1", "mini:2"))
  expect_identical(covered_rows(home), no_rows("guidelines_covered"))
  checkit::expect_rule_green("guidelines_covered", covered_findings(home))
})

test_that("a tag that names no item gives a WARN guidelines_covered, also a tag of a checklist that is not there", {
  home <- local_home()
  write_mini_coverage(
    home,
    c("mini:1", "mini:2", "mini:3", "mini:99", "strobe:99")
  )
  expect_identical(
    covered_rows(home),
    rows(
      "guidelines_covered",
      "WARN",
      c("v01_functions/blocks.R", "v01_functions/blocks.R"),
      c(
        paste0(
          "v01_functions/blocks.R: the block \"Effect\" names mini:99, ",
          "and no file guidelines/*.yml has that item"
        ),
        paste0(
          "v01_functions/blocks.R: the block \"Effect\" names strobe:99, ",
          "and no file guidelines/*.yml has that item"
        )
      )
    )
  )
})

test_that("guidelines_covered reads the blocks.R of the newest version only, and a broken checklist gives it no finding", {
  home <- local_home()
  write_mini_coverage(home, c("mini:1", "mini:2", "mini:99"))
  # v02 names mini:1 only. The tags of v01 count no more.
  dir.create(file.path(home, "v02_functions"))
  write_lines(
    home,
    "v02_functions/blocks.R",
    sub(
      "c(\"mini:1\", \"mini:2\", \"mini:99\")",
      "c(\"mini:1\")",
      readLines(file.path(home, "v01_functions", "blocks.R")),
      fixed = TRUE
    )
  )
  expect_identical(
    covered_rows(home)$detail,
    paste0(
      "guidelines/mini.yml: no block of v02_functions/blocks.R names ",
      "the result item mini:2 in its items"
    )
  )
  # A file that breaks the schema gives guidelines_valid a FAIL, and
  # guidelines_covered nothing for its items or its tags.
  unlink(file.path(home, "v02_functions"), recursive = TRUE)
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines("mini", entry_text("1", kind = "maybe"))
  )
  expect_identical(covered_rows(home), no_rows("guidelines_covered"))
  expect_identical(valid_rows(home)$status, "FAIL")
})

# One entry of a checklist file: the item id `item`, the kind `kind` and
# the extra lines `extra`, as the lines of guidelines/<x>.yml.
na_entry <- function(item, kind = "result", extra = character(0)) {
  return(c(
    paste0("  - item: \"", item, "\""),
    "    section: Results",
    "    topic: Main results",
    paste0("    kind: ", kind),
    paste0("    ", extra, recycle0 = TRUE),
    paste0("    text: \"Report item ", item, "\"")
  ))
}

# Writes guidelines/mini.yml in `home` with the entries `entries`, each the
# lines of na_entry().
write_mini <- function(home, entries) {
  return(write_lines(
    home,
    "guidelines/mini.yml",
    c("id: mini", "title: MINI", "items:", unlist(entries))
  ))
}

# Writes `version`_functions/blocks.R in `home` with one block "Effect"
# whose items are the tags `tags`.
write_effect_block <- function(home, tags, version = "v01") {
  return(write_lines(
    home,
    paste0(version, "_functions/blocks.R"),
    c(
      "blocks <- list(",
      "  \"Effect\" = pbn::block(",
      "    function(results) results$effect,",
      "    format = \"ci\",",
      paste0("    items = c(", paste0("\"", tags, "\"", collapse = ", "), ")"),
      "  )",
      ")"
    )
  ))
}

test_that("with keys = \"not_applicable\" guidelines_valid passes an entry with not_applicable of one string", {
  home <- local_home()
  write_mini(
    home,
    list(
      na_entry("1", extra = "not_applicable: \"no exposure in this design\""),
      na_entry("2", kind = "prose", extra = "not_applicable: \"no protocol\"")
    )
  )
  expect_identical(
    valid_rows(home, "not_applicable"),
    no_rows("guidelines_valid")
  )
  checkit::expect_rule_green(
    "guidelines_valid",
    valid_findings(home, "not_applicable")
  )
})

test_that("with keys = \"not_applicable\" guidelines_valid fails not_applicable that is empty, a list or a number", {
  home <- local_home()
  write_mini(
    home,
    list(
      na_entry("1", extra = "not_applicable: \"\""),
      na_entry("2", extra = "not_applicable: [a, b]"),
      na_entry("3", extra = "not_applicable: 3"),
      na_entry("4", extra = "not_applicable:")
    )
  )
  expect_identical(
    valid_rows(home, "not_applicable"),
    rows(
      "guidelines_valid",
      "FAIL",
      "guidelines/mini.yml",
      paste0(
        "guidelines/mini.yml: ",
        "item 1: the key not_applicable is not one string; ",
        "item 2: the key not_applicable is not one string; ",
        "item 3: the key not_applicable is not one string; and 1 more"
      )
    )
  )
  checkit::expect_rule_red(
    "guidelines_valid",
    valid_findings(home, "not_applicable")
  )
})

test_that("with keys = character(0) the key not_applicable fails guidelines_valid, and guidelines_covered gives the file no finding", {
  home <- local_home()
  write_mini(
    home,
    list(na_entry("1", extra = "not_applicable: \"no exposure\""))
  )
  write_effect_block(home, "mini:1")
  expect_identical(
    valid_rows(home)$detail,
    "guidelines/mini.yml: item 1: the key not_applicable is not a key of an item"
  )
  expect_identical(covered_rows(home), no_rows("guidelines_covered"))
})

test_that("the default keys pass not_applicable, and keys = character(0) FAILs it with the full detail", {
  home <- local_home()
  write_mini(
    home,
    list(na_entry("1", extra = "not_applicable: \"no exposure\""))
  )
  expect_identical(
    rule_guidelines_valid(home, list())$detail,
    character(0)
  )
  expect_identical(
    rule_guidelines_valid(home, list(), keys = character(0))$detail,
    "guidelines/mini.yml: item 1: the key not_applicable is not a key of an item"
  )
})

test_that("with keys = \"not_applicable\" guidelines_covered gives no WARN for a result item with not_applicable", {
  home <- local_home()
  write_mini(
    home,
    list(
      na_entry("1"),
      na_entry("2", extra = "not_applicable: \"no exposure\"")
    )
  )
  write_effect_block(home, "mini:1")
  expect_identical(
    covered_rows(home, "not_applicable"),
    no_rows("guidelines_covered")
  )
  checkit::expect_rule_green(
    "guidelines_covered",
    covered_findings(home, "not_applicable")
  )
})

test_that("with keys = \"not_applicable\" a block that names an item with not_applicable gives a WARN guidelines_covered", {
  home <- local_home()
  write_mini(
    home,
    list(
      na_entry("1"),
      na_entry("2", extra = "not_applicable: \"no exposure\"")
    )
  )
  write_effect_block(home, c("mini:1", "mini:2"))
  expect_identical(
    covered_rows(home, "not_applicable"),
    rows(
      "guidelines_covered",
      "WARN",
      "v01_functions/blocks.R",
      paste0(
        "v01_functions/blocks.R: the block \"Effect\" names mini:2, which ",
        "is tagged but marked not applicable in guidelines/*.yml"
      )
    )
  )
  checkit::expect_rule_red(
    "guidelines_covered",
    covered_findings(home, "not_applicable"),
    level = "warn"
  )
})

# Writes guidelines/mini.yml in `home` with one entry of the kind `kind`
# and the extra lines `extra`.
write_mini_reported <- function(home, kind, extra) {
  return(write_lines(
    home,
    "guidelines/mini.yml",
    c(
      "id: mini",
      "title: MINI",
      "items:",
      "  - item: \"1\"",
      "    section: Methods",
      "    topic: Causal model",
      paste0("    kind: ", kind),
      paste0("    ", extra),
      "    text: \"Show the assumed causal model\""
    )
  ))
}

# One FAIL of guidelines_valid on guidelines/mini.yml for the problem
# `problem` of its item 1.
mini_fail <- function(problem) {
  return(rows(
    "guidelines_valid",
    "FAIL",
    "guidelines/mini.yml",
    paste0("guidelines/mini.yml: item 1: ", problem)
  ))
}

test_that("with the default keys, guidelines_valid passes reported_in of one string on a prose and an author item", {
  home <- local_home()
  for (kind in c("prose", "author")) {
    write_mini_reported(
      home,
      kind,
      "reported_in: \"Methods, Statistical analysis; Figure S1\""
    )
    expect_identical(
      rule_guidelines_valid(home, list())$status,
      character(0),
      label = kind
    )
  }
  fn <- function(path, files) return(rule_guidelines_valid(path, files))
  checkit::expect_rule_green(
    "guidelines_valid",
    checkit_findings(home, "guidelines_valid", fn)
  )
})

test_that("with the default keys, guidelines_valid fails reported_in on a result item, with not_applicable, and of another type than one string", {
  home <- local_home()
  keys <- c("not_applicable", "reported_in")
  write_mini_reported(home, "result", "reported_in: \"Results\"")
  expect_identical(
    valid_rows(home, keys),
    mini_fail(paste(
      "it has the key reported_in, and the location of a result item comes",
      "from its blocks"
    ))
  )
  checkit::expect_rule_red("guidelines_valid", valid_findings(home, keys))
  write_mini_reported(
    home,
    "prose",
    c("reported_in: \"Methods\"", "not_applicable: \"no model\"")
  )
  expect_identical(
    valid_rows(home, keys),
    mini_fail("it has both the keys not_applicable and reported_in")
  )
  for (bad in c("reported_in: 3", "reported_in: \"\"", "reported_in:")) {
    write_mini_reported(home, "prose", bad)
    expect_identical(
      valid_rows(home, keys),
      mini_fail("the key reported_in is not one string"),
      label = bad
    )
  }
  write_mini_reported(home, "prose", "reported_in: [Methods, Results]")
  expect_identical(
    valid_rows(home, keys),
    mini_fail("the key reported_in is not one string")
  )
})

test_that("with keys = \"not_applicable\", guidelines_valid fails reported_in on a prose item as an unknown key", {
  home <- local_home()
  write_mini_reported(home, "prose", "reported_in: \"Methods\"")
  expect_identical(
    valid_rows(home, "not_applicable"),
    mini_fail("the key reported_in is not a key of an item")
  )
})

# The layout of writeit: the label is a folder results/vNNN, and the blocks
# are writeit::block() calls in manuscript/blocks.R.

test_that("with the writeit defaults, guidelines_covered reads manuscript/blocks.R and WARNs a result item without a block", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_mini_coverage(home, "mini:1")
  # The pbn layout block file is not the blocks file of writeit.
  write_lines(
    home,
    "manuscript/blocks.R",
    sub(
      "pbn::block",
      "writeit::block",
      readLines(file.path(home, "v01_functions", "blocks.R")),
      fixed = TRUE
    )
  )
  found <- rule_guidelines_covered(home, list())
  rownames(found) <- NULL
  expect_identical(
    found,
    rows(
      "guidelines_covered",
      "WARN",
      "guidelines/mini.yml",
      paste0(
        "guidelines/mini.yml: no block of manuscript/blocks.R names ",
        "the result item mini:2 in its items"
      )
    )
  )
  fn <- function(path, files) return(rule_guidelines_covered(path, files))
  checkit::expect_rule_red(
    "guidelines_covered",
    checkit_findings(home, "guidelines_covered", fn, "warn"),
    level = "warn"
  )
})

test_that("with the writeit defaults, guidelines_covered passes when a writeit::block() names each result item", {
  home <- withr::local_tempdir()
  dir.create(file.path(home, "results", "v001"), recursive = TRUE)
  write_mini_coverage(home, c("mini:1", "mini:2"))
  write_lines(
    home,
    "manuscript/blocks.R",
    sub(
      "pbn::block",
      "writeit::block",
      readLines(file.path(home, "v01_functions", "blocks.R")),
      fixed = TRUE
    )
  )
  expect_identical(
    rule_guidelines_covered(home, list())$detail,
    character(0)
  )
  fn <- function(path, files) return(rule_guidelines_covered(path, files))
  checkit::expect_rule_green(
    "guidelines_covered",
    checkit_findings(home, "guidelines_covered", fn, "warn")
  )
})

test_that("with the writeit defaults, guidelines_valid fails a broken file in guidelines/ and passes the fixtures", {
  home <- withr::local_tempdir()
  copy_guidelines(home)
  fn <- function(path, files) return(rule_guidelines_valid(path, files))
  checkit::expect_rule_green(
    "guidelines_valid",
    checkit_findings(home, "guidelines_valid", fn)
  )
  write_lines(
    home,
    "guidelines/mini.yml",
    guideline_lines("mini", entry_text("1", kind = "maybe"))
  )
  expect_identical(
    rule_guidelines_valid(home, list())$detail,
    "guidelines/mini.yml: item 1: the kind maybe is not result, prose or author"
  )
  checkit::expect_rule_red(
    "guidelines_valid",
    checkit_findings(home, "guidelines_valid", fn)
  )
})

test_that("newest_label() gives the last label in radix order, or NA, and fill_template() puts it in {version}", {
  home <- withr::local_tempdir()
  expect_identical(
    newest_label(home, "results/*", "^(v[0-9]{3})$"),
    NA_character_
  )
  for (v in c("v002", "v010", "v001", "old")) {
    dir.create(file.path(home, "results", v), recursive = TRUE)
  }
  expect_identical(newest_label(home, "results/*", "^(v[0-9]{3})$"), "v010")
  expect_identical(
    fill_template("{version}_functions/blocks.R", "v01"),
    "v01_functions/blocks.R"
  )
  # With no label, a blocks file with {version} gives no tag, and the
  # template is the path of the finding.
  home2 <- withr::local_tempdir()
  write_mini_coverage(home2, "mini:1")
  unlink(file.path(home2, "v01_functions"), recursive = TRUE)
  expect_identical(
    covered_rows(home2)$detail,
    paste0(
      "guidelines/mini.yml: no block of {version}_functions/blocks.R names ",
      "the result item ",
      c("mini:1", "mini:2"),
      " in its items"
    )
  )
})

test_that("the rules stop on a bad keys or guidelines argument", {
  home <- withr::local_tempdir()
  expect_error(
    rule_guidelines_valid(home, list(), keys = "foo"),
    paste0(
      "`keys` must be a character vector of distinct keys out of ",
      "\"not_applicable\" and \"reported_in\"."
    ),
    fixed = TRUE
  )
  expect_error(
    rule_guidelines_covered(home, list(), guidelines = NA_character_),
    "`guidelines` must be one string, the folder of the checklist files.",
    fixed = TRUE
  )
})

# An absent file ------------------------------------------------------------------

test_that("guidelines_valid and guidelines_covered give a SKIP without a checklist file", {
  home <- local_home()
  skip <- function(rule) {
    return(rows(
      rule,
      "SKIP",
      "",
      "there is no checklist file guidelines/*.yml"
    ))
  }
  expect_identical(valid_rows(home), skip("guidelines_valid"))
  expect_identical(covered_rows(home), skip("guidelines_covered"))
  # Also with an empty folder, and with a block that names an item.
  dir.create(file.path(home, "guidelines"))
  write_effect_block(home, "mini:1")
  expect_identical(valid_rows(home), skip("guidelines_valid"))
  expect_identical(covered_rows(home), skip("guidelines_covered"))
})

test_that("guidelines_covered gives a SKIP when no result item needs a block and the blocks file is absent", {
  home <- local_home()
  write_mini(home, list(na_entry("1", kind = "prose")))
  expect_identical(
    covered_rows(home),
    rows(
      "guidelines_covered",
      "SKIP",
      "v01_functions/blocks.R",
      "there is no file v01_functions/blocks.R"
    )
  )
  write_lines(home, "v01_functions/blocks.R", "blocks <- list()")
  expect_identical(covered_rows(home), no_rows("guidelines_covered"))
})
