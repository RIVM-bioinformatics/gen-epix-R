---
name: update-clients
description: >-
  Update the genepixR R clients (CaseDB, SeqDB, OMOPDB, commondb) after changes
  in the Python clients, commands or domain models of gen-epix-api: find the
  differences with the recorded revision, regenerate the classes, port new or
  changed methods, ask before breaking changes and validate with the parity
  test. Use when asked to update, sync or catch up gen-epix-R with
  gen-epix-api. Needs a sibling gen-epix-api checkout with its .venv and R with
  roxygen2. Not for changing gen-epix-api.
argument-hint: "[gen-epix-api revision]"
---

# Update the R clients

The R package ports the Python clients of `gen-epix-api`. The revision that it
ports is in `inst/extdata/api-revision.txt`.

| Part | Source | Edit by hand |
|---|---|---|
| `R/generated-*.R`, `man/`, `NAMESPACE` | `tools/generate_from_api.py` | No |
| Classes, fields, enumerations, CRUD routes, default timeouts, docstrings | Generator | No |
| Client methods in `R/*-client.R` | Python client methods | Yes |
| Methods and computed fields of models in `R/base-members-*.R` | Python model classes | Yes |
| Exception lists in `tools/api_probe.py` | Decisions | Yes, with a cause |

## Repository rules

Read `AGENTS.md` at the repository root, if it exists. A `## Skill rules:
update-clients` section there overrides the defaults in this skill.

## Prerequisites

- `gen-epix-api` in the same parent folder, with its `.venv`.
- R with `roxygen2` and `testthat`. Set `RSCRIPT` if `Rscript` is not on the
  `PATH`.

Stop and tell the user if one of these is missing. Commit or stash nothing
yourself; ask if the work copy has changes that the update would mix with.

## 1. Find the differences

1. Run `git -C ../gen-epix-api fetch`.
2. Take the new revision from the argument, by default `origin/main`.
3. Read `<recorded>` from `inst/extdata/api-revision.txt`. Check
   `git -C ../gen-epix-api merge-base --is-ancestor <recorded> <new>`. If it
   fails, `<new>` does not contain all ported changes, for example because the
   recorded revision is on an unmerged branch. Ask before you continue.
4. Read the changes in the clients, commands, models and CRUD routes:

   ```console
   git -C ../gen-epix-api diff <recorded>..<new> --stat -- ":(glob)gen_epix/*/services/client.py" gen_epix/fastapp/client.py gen_epix/commondb/client_factory.py ":(glob)gen_epix/*/api/**" ":(glob)gen_epix/*/domain/**" gen_epix/fastapp/model.py gen_epix/fastapp/api gen_epix/filter gen_epix/etl
   ```

   Then read the diff of each listed file. The parity test compares names,
   fields and docstrings. It does not compare method bodies, request bodies,
   routes or timeouts, so this step is necessary.
5. Run `python tools/generate_from_api.py --revision <new>`. It writes the
   generated files and records `<new>`.
6. Run the parity test. It shows missing and additional methods and members:

   ```console
   Rscript -e "testthat::test_file('tests/integration/test-api-parity.R', stop_on_failure = TRUE)"
   ```

   A skipped parity test stops this skill.

## 2. Decide per difference

A change is a breaking change if R code that works before the update does not
work after it, or gives a different result.

| Difference in `gen-epix-api` | Action in `gen-epix-R` | Ask first |
|---|---|---|
| New client method | Write the R method and its test. | No |
| Different method body, route or timeout | Change the R method and its test. | Only for a breaking change |
| New model, command, optional field, enumeration value or docstring | Regenerate. | No |
| New or different model method or computed field | Write the member and its test. | Only for a breaking change |
| Removed or renamed method, class, field or enumeration value | Change the R code. | Yes |
| Different type of an argument or return value, or a new required field | Change the R code. | Yes |
| New custom validator | Do not port it. Report a class without a `Model validation:` section in its docstring. | No |

Record all questions and continue with the other differences. Then ask the
questions at one time. Do not make a breaking change without an answer. For a
breaking change, raise the minor version in `DESCRIPTION` and add the change to
the README.

## 3. Write the code

### Client methods

Add the method to the class of the application with the name of the Python
handler, as `function(cmd)`:

- `request_fields(cmd, "<CommandClassName>", <fields sent>)` checks the command
  and returns those fields in wire form. Fields that are not sent must keep their
  default, so list exactly the fields of the Python request body. Pass fields
  that the request takes from the command itself, such as binary content, in
  `raw`.
- `private$send_command(cmd, method, path, body, query)` sends the request. The
  paths are relative to `/v1`.
- `decode_object(<model class>, response)` and `decode_many()` decode results.
  `named_values()` and `named_logical()` decode maps.
- `private$send_whole_command(cmd, classname, path)` for a Python request that
  sends the whole command (`model=cmd`).
- `private$update_association()` for association updates,
  `private$send_stream()` for streamed text.

Test it in `tests/testthat/test-<app>-client.R` with `local_requests()` from
`helper-http.R`. Then regenerate: the generator writes the documentation of the
methods that exist.

### Model members

Add the function to the list `<Owner>_methods`, `<Owner>_active` (computed
fields and properties), `<Owner>_static` or `<Owner>_class_methods` in
`R/base-members-*.R`, where `<Owner>` is the Python class that defines the
member. Keep each name at the start of a line with 4 spaces, as the generator
reads the lists. Class methods get the R class as their first argument, `cls`.
If the member uses a new class constant, add it to `class_constants()` in
`tools/api_probe.py`. Compare results such as hashes with results from Python.

### Exceptions and serializers

- Names that R changes or leaves out are in `RENAMED_METHODS`,
  `EXCLUDED_METHODS` and `EXCLUDED_MODEL_MEMBERS` of `tools/api_probe.py`. Add
  an entry only with a cause. Remove an entry that no longer applies; the parity
  test reports it.
- The generator stops at an unknown pydantic serializer. Check the wire format
  that it produces, handle it if needed, and add it to `PLAIN_SERIALIZERS` or
  `JSON_STRING_SERIALIZERS`.
- The DNA-COMPACT and JDNA sequence codecs are not ported.

## 4. Validate

Regenerate once more, then all of these must pass:

```console
python tools/generate_from_api.py --check
python -m unittest discover -s tools/tests
Rscript -e "testthat::test_local()"
Rscript -e "testthat::test_file('tests/integration/test-api-parity.R', stop_on_failure = TRUE)"
R CMD build .
R CMD check --no-manual genepixR_<version>.tar.gz
```

`R CMD check` must give no errors and no warnings. Delete the built package and
check folder afterwards. If `roxygen2` reports an unresolved link to a topic that
the update adds, run the generator again.

When a CaseDB application is available, also run `tests/integration/test-stack.R`
and `test-clustering-stack.R`.

## 5. Report

Report the old and new revision, the changed methods and members, the breaking
changes with the answers, classes without a `Model validation:` section, defects
found in `gen-epix-api`, and the results of the checks.

## Safety rules

- Only read `gen-epix-api`: fetching is allowed, do not switch its branch or
  change its files.
- Do not commit, push or open a pull request unless asked.
- Do not edit generated files by hand.
- Do not add exceptions or weaken tests to make the parity test pass.
- Do not make breaking changes without an answer from the user.
