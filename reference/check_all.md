# Check a project against the rules of writeit

`check_all()` runs the rules of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
and the general rules of
[`checkit::general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.html)
on the project in `home`. It makes one call of
[`checkit::check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.html).

## Usage

``` r
check_all(
  home = ".",
  config = "writeit.yml",
  texts = list(),
  messages = writeit_messages()
)
```

## Arguments

- home:

  The top folder of the project.

- config:

  The name of the config file in `home`.

- texts:

  The texts of the general rules, as the argument `texts` of
  [`checkit::general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.html).

- messages:

  The texts that name a function, as
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives them. The rules get them, and the errors about the config file
  name the function `check_all` and the help topic `check_help` of this
  list.

## Value

Invisibly, the findings: a data.frame with the columns `rule`, `status`,
`path` and `detail`, as
[`checkit::folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.html)
gives them.

## Details

The rules run in the order of the registry: the rules of stage `"H"`,
then those of stage `"M"`, then the general rules. Each rule runs once.

The config file `config` names the rule set with the key `extends`, such
as `extends: writeit_2026_12_03`. The rule sets are the files of the
folder `rules` of writeit. The config file MAY change the level and the
parameters of a rule, and allow paths, as
[`checkit::folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.html)
tells. `check_folder()` prints a line for each finding. In a session
that is not interactive, it quits R with status 1 after a FAIL.

## See also

Other rules:
[`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md),
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)

## Examples

``` r
home <- file.path(tempdir(), "writeit_check_example")
dir.create(home)
writeLines("extends: writeit_2026_12_03", file.path(home, "writeit.yml"))
found <- check_manuscript(home)
#> Rules: writeit_2026_12_03, 0 overrides, 0 allowed paths (writeit.yml)
#> PASS  built_layout  the top of the newest draft folder manuscript/built/{version} holds only the .docx files, the copies of writeit::copy_outputs() and the folder resources
#> PASS  built_outputs_current  each file of results/{analysis}/output has a copy with the same md5 in the newest draft folder manuscript/built/{version}, and no other file there has an output name
#> PASS  built_reads_own_version  each call of writeit::txt and writeit::read_blocks in the newest draft folder manuscript/built/{version} reads the analysis version of the draft
#> PASS  draft_names  each folder of manuscript/built and each .docx file of manuscript/manual has a name that matches its pattern
#> PASS  display_numbering  every output name and sheet name has a number or nonum_, and there is no manuscript to match
#> PASS  guidelines_valid  each guidelines/*.yml follows the checklist schema
#> PASS  guidelines_covered  each result item of guidelines/*.yml has a block, and each item of a block is in guidelines/*.yml
#> SKIP  methods_no_results  there is no label, because no entry results/* matches ^(v[0-9]{3})$, so there are no block values
#> PASS  limitations_heading  there is no manuscript text
#> PASS  no_plot_title  no .R file gives a figure a title
#> PASS  no_plot_subtitle  no .R file gives a figure a subtitle
#> PASS  no_plot_caption  no .R file gives a figure a caption
#> PASS  rule_set_pinned  each package of the rule set is installed at its minimum version or newer
#> PASS  lower_case_names  no capital letter in a name
#> PASS  frozen_versions_unchanged  no file of a frozen manifest changed, came or went after checkit::freeze()
#> PASS  changelog_with_code  the project is not a git repository, so nothing to compare
#> PASS  gitexclude_not_tracked  the project is not a git repository, so nothing to check
#> PASS  loc_per_file  no .R file has more than 1000 code lines
#> PASS  cyclomatic_complexity  no function of an .R file has a cyclomatic complexity above 15
#> PASS  comment_share  no .R file has more than 25% comment lines
#> PASS  no_environment_variables  no .R file calls Sys.getenv or Sys.setenv
#> PASS  no_local_assign  no .R file calls local, assign, delayedAssign, assignInNamespace or assignInMyNamespace, or uses <<- or ->>
#> PASS  no_escape_hatches  no .R file calls suppressWarnings(), suppressMessages(), try(), tryCatch() or withCallingHandlers()
#> PASS  no_absolute_paths  no .R file has an absolute path or a file.path() from a string
#> 23 PASS, 0 WARN, 0 FAIL, 1 SKIP, 0 OFF
table(found$status)
#> 
#> PASS SKIP 
#>   23    1 
unlink(home, recursive = TRUE)
```
