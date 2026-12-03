# writeit 2026.12.3

- First version: the package frame.
- New `check_results()` checks a results object on 6 rules and gives PASS, FAIL or SKIP for each. New `writeit_messages()` gives the texts that name a function in a finding.
- New `write_results()` adds a manifest to a results object and writes it with qs2. It writes no file when `check_results()` gives a FAIL.
- New `block()`, `check_blocks()`, `make_blocks()`, `write_blocks()` and `read_blocks()` declare and check the blocks, write their raw values to a blocks file, and read that file. `make_blocks()` writes no file when a block fails.
- New `txt()` formats the raw value of a block with a project formatter or a house formatter, and returns one cell as a string. New `house_formatters()` gives the 5 house formatters `ci`, `p`, `effect`, `n_pct` and `mean_sd`.
