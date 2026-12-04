# This file runs last, after each test file has recorded its red and green
# findings with checkit.

test_that("each rule of writeit_rules() has a red and a green test", {
  checkit::expect_rules_covered(writeit_rules())
})

# The rules of check_results() and check_blocks() of 2a that are not rules
# of writeit_rules(). Their functions are not rule functions of checkit, so
# a stub stands in for each.
stub <- function(path, files) {
  return(NULL)
}

test_that("each rule of check_results() and check_blocks() has a red and a green test", {
  registry <- list(
    element_names = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    allowed_objects = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    no_row_per_person = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    manifest_data = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    manifest_source = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    results_current = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    blocks_list = checkit::rule(fn = stub, pass_detail = "", fix = ""),
    block_class = checkit::rule(fn = stub, pass_detail = "", fix = "")
  )
  checkit::expect_rules_covered(registry)
})
