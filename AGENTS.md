# AGENTS.md

## Skill rules: create-unit-test

- Language: R with `testthat` (3rd edition), not the Python adapter.
- `R/<name>.R` is tested by `tests/testthat/test-<name>.R`; no subfolders.
- `inst/templates/<name>.R` is tested by `tests/testthat/test-template-<name>.R`
  with hyphens for underscores, which sources it. The inventory script reports
  these tests as unmatched.
- No own test file: `generated-*.R`, `base-members-helpers.R`, `utils.R`.
- Shared test code goes in `tests/testthat/helper-*.R`.
- Run one file: `Rscript -e "testthat::test_local(filter = '^<name>$')"`
- R edge cases: `NULL`, `NA`, length 0 or above 1, integer vs double, named vs
  unnamed lists.
- Python tools in `tools/` keep their tests in `tools/tests/`.
