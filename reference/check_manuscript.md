# Check the manuscript of a project against the rules of writeit

`check_manuscript()` is
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
without the rules of stage `"H"`. It runs the rules of stage `"M"` of
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md),
then the general rules, in one call of
[`checkit::check_folder()`](https://www.rwhite.no/checkit/reference/check_folder.html).

## Usage

``` r
check_manuscript(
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

Invisibly, the findings, as
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md)
gives them.

## See also

Other rules:
[`check_all()`](https://www.rwhite.no/writeit/reference/check_all.md),
[`writeit_rules()`](https://www.rwhite.no/writeit/reference/writeit_rules.md)
