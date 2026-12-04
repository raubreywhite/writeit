# The rules of writeit

`writeit_rules()` gives the rules of writeit as a registry of checkit: a
named list of
[`checkit::rule()`](https://www.rwhite.no/checkit/reference/rule.html)
entries.
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
and
[`check_manuscript()`](https://www.rwhite.no/writeit/reference/check_manuscript.md)
run it with the rule set that `writeit.yml` names. The set
`writeit_2026_12_03` holds 16 of the rules, and the set
`writeit_2026_12_04` holds all 20.

## Usage

``` r
writeit_rules(stage = c("H", "M"), messages = writeit_messages())
```

## Arguments

- stage:

  The stages of the rules: one or more of `"H"` and `"M"`. The rules of
  `"H"` come first, whatever the order of `stage`.

- messages:

  The texts that name a function, as
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives them. The rules that take the argument `messages` get it as its
  default value.

## Value

A named list of
[`checkit::rule()`](https://www.rwhite.no/checkit/reference/rule.html)
entries: 4 rules of stage `"H"`, then 16 rules of stage `"M"`, each of
the selected stages.

## Details

The rules of stage `"H"` check the handover from the analysis to the
paper:

- `results_contract`: each results file of the newest label passes the
  checks of
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md).
  The rule set locks it.

- `results_current`: the md5 values of the manifest of each results file
  match the files on the disk. `inert` names the files that the
  comparison leaves out.

- `blocks_list`: the file `blocks_file` assigns `blocks`, a list of
  blocks. No other code file and no `script` uses a name of that file.
  `others` holds the globs of the other code files, and an empty
  `others` means each code file.

- `check_blocks`: the names of the block values of the newest label are
  the names of `blocks`, in order.

The rules of stage `"M"` check the manuscript:

- `built_layout`: the top of the newest draft folder holds only the
  `.docx` files, the output copies and the folder `resources`.

- `built_outputs_current`: each output file of the analysis version of
  the newest draft has a copy with the same md5 in the draft folder.

- `built_reads_own_version`: each call of `calls` in the draft folder
  reads the analysis version of the draft.

- `draft_names`: each folder of `built` matches `draft_pattern`, and
  each `.docx` file of `manual` matches `manual_pattern`.

- `display_numbering`: each output name and sheet name has a number,
  such as `fig_1`, `fig_s1`, `fig_ed1`, `tab_1`, `tab_s1` or `tab_ed1`,
  or starts with `nonum_`. The manuscript cites each series in the order
  1, 2, 3.

- `guidelines_valid`: each checklist file follows the schema of
  [`read_guidelines()`](https://www.rwhite.no/writeit/reference/read_guidelines.md).

- `guidelines_covered`: each result item of a checklist file has a
  block, and each item of a block is in a checklist file. The rule set
  gives it the level `warn`.

- `methods_no_results`: the Methods section of the manuscript holds no
  formatted value of a block.

- `limitations_heading`: the Discussion section of each manuscript file
  has a heading that holds the word "limitation".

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
`writeit.yml` MAY change them. A detail or a fix that names a function
or a help topic takes the text from `messages`.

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
#>  [7] "built_reads_own_version" "draft_names"            
#>  [9] "display_numbering"       "guidelines_valid"       
#> [11] "guidelines_covered"      "methods_no_results"     
#> [13] "limitations_heading"     "no_plot_title"          
#> [15] "no_plot_subtitle"        "no_plot_caption"        
#> [17] "no_em_dash"              "no_list_lines"          
#> [19] "no_internal_names"       "cross_references_found" 
names(writeit_rules("H"))
#> [1] "results_contract" "results_current"  "blocks_list"      "check_blocks"    
```
