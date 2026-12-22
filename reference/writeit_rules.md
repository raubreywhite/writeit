# The rules of writeit

`writeit_rules()` gives the rules of writeit as a registry of checkit: a
named list of
[`checkit::rule()`](https://www.rwhite.no/checkit/reference/rule.html)
entries.
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
and
[`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md)
run it with the rule set that `writeit.yml` names. The set
`writeit_2026_12_22` holds all 21 rules.

## Usage

``` r
writeit_rules(stage = c("H", "M"))
```

## Arguments

- stage:

  The stages of the rules: one or more of `"H"` and `"M"`. The rules of
  `"H"` come first, whatever the order of `stage`.

## Value

A named list of
[`checkit::rule()`](https://www.rwhite.no/checkit/reference/rule.html)
entries: 4 rules of stage `"H"`, then 17 rules of stage `"M"`, each of
the selected stages.

## Details

The rules of stage `"H"` check the handover from the analysis to the
paper:

- `results_contract`: each results file passes the checks of
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md).
  A results file without a manifest fails. So does a version of the
  manifest that is not the label of the folder, also `NA`. The rule set
  locks it.

- `results_current`: the md5 values of the manifest of each results file
  match the files on the disk. `inert` names the files that the
  comparison leaves out.

- `blocks_list`: the file `blocks_file` has the shape of
  [`blocks_stamp()`](https://www.rwhite.no/writeit/reference/blocks_stamp.md):
  functions, and one assignment of `blocks`, a list of blocks. The
  format of each block is a function of `formatters_file` or a house
  formatter, and
  [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) gives the
  shape of that file. No other code file and no `script` uses a name of
  that file. `others` holds the globs of the other code files, and an
  empty `others` means each code file.

- `check_blocks`: the newest block values and those of the version of
  the newest draft pass the check of
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md).
  So a change of the results file or of a block function after
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  fails. `results_file` names the results file, and `""` means
  `results.qs2` beside `blocks_values`. The rule gives SKIP when the
  version of the newest draft has no block values.

A blocks file `blocks_values` or a draft folder needs the results file
and `blocks_file` of its version. The blocks file is that of the newest
version that has one, also when a newer results folder is empty.
`results_contract` and `results_current` check the results files of the
newest label, of that blocks file and of the newest draft folder. No
rule of stage `"H"` gives PASS when its file is absent:

- `results_contract` and `results_current` fail when the results file is
  absent and needed. With the parameter `blocks_only: true`, they give a
  SKIP that names the file. The default is `false`.

- `check_blocks` and `methods_no_results` fail block values whose
  results file is absent. With `blocks_only: true`, they do not compare
  the absent file, and they still compare the code of the blocks.

- `blocks_list` fails when `blocks_file` is absent and needed.

- Each of the three gives SKIP when nothing needs the absent file.

The rules of stage `"M"` check the manuscript:

- `built_layout`: the top of the newest draft folder holds only the
  `.docx` files, the output copies and the folder `resources`.

- `built_outputs_current`: each output file of the analysis version of
  the newest draft has a copy with the same md5 in the draft folder. A
  draft whose output folder is absent fails.

- `draft_current`: the newest draft, and the figures and the tables of
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md),
  are not older than the values and the code of the blocks. It compares
  the records of
  [`render_built()`](https://www.rwhite.no/writeit/reference/render_built.md)
  and
  [`draw_blocks()`](https://www.rwhite.no/writeit/reference/draw_blocks.md)
  with the files as they are now. A draft without its record fails. So
  does a file of the draft that changed after the render, and a `.docx`
  that the last build did not write. The rule gives SKIP when there is
  no draft and no block values.

- `built_reads_own_version`: each call of `calls` in the draft folder
  reads the analysis version of the draft.

- `draft_names`: each folder of `built` matches `draft_pattern`, and
  each `.docx` file of `manual` matches `manual_pattern`. It gives SKIP
  when there is no such folder and no such file.

- `display_numbering`: each output name and sheet name has a number,
  such as `fig_1`, `fig_s1`, `fig_ed1`, `tab_1`, `tab_s1` or `tab_ed1`,
  or starts with `nonum_`. The manuscript cites each series in the order
  1, 2, 3, and matches the outputs of its own version. An absent output
  folder fails when a blocks file, a draft or a manuscript file needs
  it. The rule gives SKIP when there is no output file and no manuscript
  file.

- `guidelines_valid`: each checklist file follows the schema of
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).
  It gives SKIP when there is no checklist file.

- `guidelines_covered`: each result item of a checklist file has a
  block, and each item of a block is in a checklist file. It gives SKIP
  when there is no checklist file, or when `blocks_file` is absent and
  no result item needs a block. The rule set gives it the level `warn`.

- `methods_no_results`: the Methods section of the manuscript holds no
  formatted value of a block. An absent `blocks_file` fails when a
  blocks file or a draft needs it.

- `limitations_heading`: the Discussion section of each manuscript file
  has a heading that holds the word "limitation".

  `display_numbering`, `methods_no_results` and `limitations_heading`
  fail a newest draft folder without a manuscript file. The two last
  fail a manuscript in which no file has the section `heading`, and give
  SKIP when there is no draft and no manuscript file.

- `no_plot_title`, `no_plot_subtitle` and `no_plot_caption`: no `.R`
  file gives a figure a title, a subtitle or a caption. The legend of a
  figure belongs in the manuscript.

- `no_em_dash`: no line of the `.md` files of the newest draft holds an
  em dash.

- `no_list_lines`: no line of the `.md` files of the newest draft is a
  list line, such as `- item` or `1. item`. A file whose name matches
  `supplement` MAY hold list lines. So MAY a section whose level-1 or
  level-2 heading is one of `lists_under`, in any case.

- `no_internal_names`: no line of the `.md` files of the newest draft
  matches one of `patterns` or `extra`, outside the reference section.
  `patterns` find a version such as `v001`, a file name such as
  `data.qs2`, the path `results/` and a name with an underscore. `extra`
  holds the patterns of the project.

- `cross_references_found`: each pointer of the `.md` files of the
  newest draft names an item with a caption or a heading. A pointer
  names a table, a figure, an Extended Data item, a Supplementary Note
  or a Supplementary Methods section. A main-text "Table N", "Figure N"
  or "Fig. N" needs no caption.
  [`cross_references()`](https://www.rwhite.no/writeit/reference/cross_references.md)
  lists each pointer beside its item.

The four rules `no_em_dash`, `no_list_lines`, `no_internal_names` and
`cross_references_found` read the `.md` files that the selection of
`methods_no_results` gives. Each gives one SKIP row when there is none.
The three text rules do not read the text of an image line, an HTML
comment, an HTML tag or a math span. A line number is the line of the
file.
[`text_notes()`](https://www.rwhite.no/writeit/reference/text_notes.md)
gives the notes for the read of the same files.

With a draft and no finding, `built_layout`, `built_outputs_current` and
`built_reads_own_version` each give one PASS row. Its detail names the
newest draft folder, such as `manuscript/built/v001_m01`. The detail of
`built_outputs_current` also names the output folder, such as
`results/v001/output`.

The rule set gives each rule its paths and patterns as parameters, and
`writeit.yml` MAY change them. A project that has its blocks and no
results file sets `blocks_only: true` for the four rules
`results_contract`, `results_current`, `check_blocks` and
`methods_no_results`.

## See also

Other rules:
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md),
[`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md)

## Examples

``` r
names(writeit_rules())
#>  [1] "results_contract"        "results_current"        
#>  [3] "blocks_list"             "check_blocks"           
#>  [5] "built_layout"            "built_outputs_current"  
#>  [7] "draft_current"           "built_reads_own_version"
#>  [9] "draft_names"             "display_numbering"      
#> [11] "guidelines_valid"        "guidelines_covered"     
#> [13] "methods_no_results"      "limitations_heading"    
#> [15] "no_plot_title"           "no_plot_subtitle"       
#> [17] "no_plot_caption"         "no_em_dash"             
#> [19] "no_list_lines"           "no_internal_names"      
#> [21] "cross_references_found" 
names(writeit_rules("H"))
#> [1] "results_contract" "results_current"  "blocks_list"      "check_blocks"    
```
