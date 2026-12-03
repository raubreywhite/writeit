# Changelog

## writeit 2026.12.3

- First version: the package frame.
- New
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  checks a results object on 6 rules and gives PASS, FAIL or SKIP for
  each. New
  [`writeit_messages()`](https://www.rwhite.no/writeit/reference/writeit_messages.md)
  gives the texts that name a function in a finding.
- New
  [`write_results()`](https://www.rwhite.no/writeit/reference/write_results.md)
  adds a manifest to a results object and writes it with qs2. It writes
  no file when
  [`check_results()`](https://www.rwhite.no/writeit/reference/check_results.md)
  gives a FAIL.
- New [`block()`](https://www.rwhite.no/writeit/reference/block.md),
  [`check_blocks()`](https://www.rwhite.no/writeit/reference/check_blocks.md),
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md),
  [`write_blocks()`](https://www.rwhite.no/writeit/reference/write_blocks.md)
  and
  [`read_blocks()`](https://www.rwhite.no/writeit/reference/read_blocks.md)
  declare and check the blocks, write their raw values to a blocks file,
  and read that file.
  [`make_blocks()`](https://www.rwhite.no/writeit/reference/make_blocks.md)
  writes no file when a block fails.
- New [`txt()`](https://www.rwhite.no/writeit/reference/txt.md) formats
  the raw value of a block with a project formatter or a house
  formatter, and returns one cell as a string. New
  [`house_formatters()`](https://www.rwhite.no/writeit/reference/house_formatters.md)
  gives the 5 house formatters `ci`, `p`, `effect`, `n_pct` and
  `mean_sd`.
