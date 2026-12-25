# Check a project against the rules of writeit

`check_all()` runs the rules of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
and the general rules of
[`checkit::general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.html)
on the project in `home`. It makes one call of
[`checkit::check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.html).

## Usage

``` r
check_all(home = ".", config = "writeit.yml", texts = list())
```

## Arguments

- home:

  The top folder of the project.

- config:

  The name of the config file in `home`.

- texts:

  The texts of the general rules, as the argument `texts` of
  [`checkit::general_rules()`](https://www.rwhite.no/checkit/reference/general_rules.html).

## Value

Invisibly, the findings: a data.frame with the columns `rule`, `status`,
`path` and `detail`, as
[`checkit::folder_findings()`](https://www.rwhite.no/checkit/reference/folder_findings.html)
gives them.

## Details

The rules run in the order of the registry: the rules of stage `"H"`,
then those of stage `"M"`, then the general rules. Each rule runs once.

The general rules that read code read each `.R` file under `R/`, and
each `.R` file in the folder `manuscript`, such as
`manuscript/blocks.R`. The rule set sets `except: [manuscript/blocks.R]`
for `loc_per_file`, so that file can have any number of lines.
`lower_case_names` passes a Word file of `manuscript/manual/` with a
name that `draft_names` asks for, such as `v001_m01_AB.docx`. Its
parameters `manual` and `manual_pattern` are those of `draft_names`:
when you change them, change them for both rules.

The config file `config` names the rule set with the key `extends`, such
as `extends: writeit_2026_12_22`. The rule sets are the files of the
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
writeLines("extends: writeit_2026_12_22", file.path(home, "writeit.yml"))
found <- check_manuscript(home)
#> Rules: writeit_2026_12_22, 0 overrides, 0 allowed paths (writeit.yml)
#> SKIP  built_layout  there is no draft, because no entry manuscript/built/* matches ^(v[0-9]{3}_m[0-9]{2})$
#> SKIP  built_outputs_current  there is no draft, because no entry manuscript/built/* matches ^(v[0-9]{3}_m[0-9]{2})$
#> SKIP  draft_current  there is no draft
#> SKIP  drawings_current  there are no block values, and no figure or table in an output folder
#> SKIP  image_paths  there is no draft
#> SKIP  word_pages  there is no draft
#> SKIP  word_pages_font  there is no draft
#> SKIP  real_values_used  there is no draft
#> SKIP  draft_is_real  there is no draft
#> SKIP  built_reads_own_version  there is no draft, because no entry manuscript/built/* matches ^(v[0-9]{3}_m[0-9]{2})$
#> SKIP  draft_names  there is no draft, because there is no folder in manuscript/built/ and no .docx file in manuscript/manual/
#> SKIP  display_numbering  there is no output file and no manuscript file, so nothing to check
#> PASS  display_names  names has no set, so no order is checked
#> SKIP  guidelines_valid  there is no checklist file guidelines/*.yml
#> SKIP  guidelines_covered  there is no checklist file guidelines/*.yml
#> SKIP  methods_no_results  there is no label, because no entry results/* matches ^(v[0-9]{3})$, so there are no block values
#> SKIP  limitations_heading  there is no draft and no manuscript file, so there is no text to check
#> PASS  document_sections  no document has a list of sections
#> PASS  no_plot_title  no .R file gives a figure a title
#> PASS  no_plot_subtitle  no .R file gives a figure a subtitle
#> PASS  no_plot_caption  no .R file gives a figure a caption
#> SKIP  no_em_dash  there is no .md file of the newest draft, so there is no text to check
#> SKIP  no_list_lines  there is no .md file of the newest draft, so there is no text to check
#> SKIP  no_internal_names  there is no .md file of the newest draft, so there is no text to check
#> SKIP  cross_references_found  there is no .md file of the newest draft, so there is no cross-reference to check
#> SKIP  pointers_kept  there is no .md file of the newest draft, so there is no pointer to check
#> SKIP  display_text_length  there is no .md file of the newest draft, so there is no display to check
#> PASS  rule_set_pinned  each package of the rule set is installed at its minimum version or newer
#> PASS  lower_case_names  no capital letter in a name
#> PASS  frozen_versions_unchanged  no file of a frozen manifest changed, came or went after checkit::freeze()
#> PASS  changelog_with_code  the project is not a git repository, so nothing to compare
#> PASS  gitexclude_not_tracked  the project is not a git repository, so nothing to check
#> PASS  loc_per_file  no .R file has more than 1000 code lines, other than manuscript/blocks.R
#> PASS  cyclomatic_complexity  no function of an .R file has a cyclomatic complexity above 15
#> PASS  comment_share  no .R file has more than 25% comment lines
#> PASS  no_environment_variables  no .R file calls Sys.getenv or Sys.setenv
#> PASS  no_local_assign  no .R file calls local, assign, delayedAssign, assignInNamespace or assignInMyNamespace, or uses <<- or ->>
#> PASS  no_escape_hatches  no .R file calls suppressWarnings(), suppressMessages(), try(), tryCatch() or withCallingHandlers()
#> PASS  no_absolute_paths  no .R file has an absolute path or a file.path() from a string
#> 17 PASS, 0 WARN, 0 FAIL, 22 SKIP, 0 OFF
table(found$status)
#> 
#> PASS SKIP 
#>   17   22 
unlink(home, recursive = TRUE)
```
