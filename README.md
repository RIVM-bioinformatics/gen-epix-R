# genepixR

`genepixR` is the R client of the CaseDB, SeqDB and OMOPDB applications of
[Gen-EpiX](https://github.com/RIVM-bioinformatics/gen-epix-api). It ports the
Python clients of `gen-epix-api`: the same method names, commands and domain
objects.

## Install

```r
install.packages("remotes")
remotes::install_github("RIVM-bioinformatics/gen-epix-R")
```

Install `chromote` as well for the interactive browser login. It opens a window of
Chrome, Chromium or, if neither is installed, Microsoft Edge.

## Connect

`create_client()` reads the settings of an application from environment
variables or a `.env` file, with the application name as prefix:

| Variable | Meaning | Default |
| --- | --- | --- |
| `CASEDB_HOST` | Host | `localhost` |
| `CASEDB_PORT` | Port | required |
| `CASEDB_PROTOCOL` | `HTTPS` or `HTTP` | `HTTPS` |
| `CASEDB_OAUTH_DISCOVERY_URL` | OpenID Connect discovery document | |
| `CASEDB_OAUTH_CLIENT_ID` | Client ID | |
| `CASEDB_OAUTH_CLIENT_SECRET` | Client secret | |
| `CASEDB_OAUTH_SCOPE` | Scope | |
| `CASEDB_SSL_CERT_FILE` | CA certificate file to trust | |
| `CASEDB_DEFAULT_REQUEST_TIMEOUT` | Timeout in seconds | 5 |

Use `SEQDB_`, `OMOPDB_` or `COMMONDB_` for the other applications. See
`?load_client_settings` for all settings. TLS verification stays on, also for
`localhost`.

```r
library(genepixR)

client <- create_client("casedb")  # OAuth 2.0 client credentials
```

To act as a human user, pass a token or a token provider. The provider is
called again when the token expires or the server answers 401.

```r
create_client("casedb", token = "eyJ...")
create_client("casedb", token_provider = token_file_provider(".token.casedb"))
create_client("casedb", token_provider = browser_token_provider("https://casedb.example"))
```

Network errors and selected HTTP status codes can be retried:

```r
policy <- RetryPolicy$new(retryable_status_codes = c(502, 503, 504), wait_schedule = c(10, 30))
client <- create_client("casedb", retry_policy = policy)
```

## Send commands

Every method takes a command object, as in Python. The commands and models of an
application are in `casedb_command` and `casedb_model` (and `seqdb_`,
`omopdb_`, `commondb_`); the allowed values of enumerations in `casedb_enum`.

```r
query <- client$retrieve_cases_by_query(
    casedb_command$RetrieveCasesByQueryCommand$new(
        case_query = casedb_model$CaseQuery$new(case_type_id = case_type_id)
    )
)
# The server returns at most a fixed number of cases per query.
stopifnot(!query$is_max_results_exceeded)
cases <- client$retrieve_cases_by_id(
    casedb_command$RetrieveCasesByIdCommand$new(
        case_type_id = case_type_id, case_ids = query$case_ids
    )
)
cases[[1]]$timed_at
```

All CRUD operations use `client$crud()`:

```r
sets <- function(...) client$crud(casedb_command$OrganizationSetCrudCommand$new(...))

all_sets <- sets(operation = "READ_ALL")
created <- sets(operation = "CREATE_ONE", objs = list(name = "Example"))
created$description <- "Updated"
sets(operation = "UPDATE_ONE", objs = created)
sets(operation = "DELETE_ONE", obj_ids = created$id)
```

Use `query_filter` for a filtered `READ_ALL`, with `return_id = TRUE` for the
IDs only. `READ_ALL` also takes `limit` and `offset`. A field that a request
does not send must keep its default; the client stops with an error otherwise.
`DELETE_ALL` takes no other arguments: it deletes all objects of the entity.

`?BaseClient` and the help page of each client list the methods.

## Domain objects

Results are [R6](https://r6.r-lib.org) objects with the fields and methods of the
Python models, for example `client$retrieve_cases_by_id()` returns `Case`
objects. R6 objects are references; `clone(deep = TRUE)` copies them, `equals()`
compares them and `to_list()` gives a plain list. Save `to_list()` results, not
the objects, when you keep data: a saved object keeps the methods of the package
version that made it.

The package does not check the validation rules of the Python models, only the
types, required fields, enumerations and limits of their fields. The server
checks the other rules. The `DNA-COMPACT` and `JDNA` sequence formats are not
supported.

## Cluster cases

`single_linkage_clusters()` clusters cases with the distances of
`retrieve_seq_distances_by_cases()`. The template script writes the clusters of
a case type to a CSV file:

```console
Rscript -e "file.copy(system.file('templates', 'cluster_cases.R', package = 'genepixR'), '.')"
Rscript cluster_cases.R <case_type_id> <threshold> clusters.csv
```

## Retrieve a line list

`retrieve_line_list()` returns the cases of a case type as a data frame. The
template script asks for the API URL and how to log in (a pasted token, a token
file, the browser, or a client ID and secret), lets you choose a case type and
prints the first five rows:

```console
Rscript -e "file.copy(system.file('templates', 'retrieve_line_list.R', package = 'genepixR'), '.')"
Rscript retrieve_line_list.R
```

Run it with `source("retrieve_line_list.R")` in an R console or RStudio to hide
the pasted token or secret and to keep `line_list` for further work. Set
`CASEDB_API_URL` to fill in the URL in advance.

The data frame has one row per case, with the columns `case_id`, `timed_at` (the
case date), `count` and one column per column of the case type, named by the
column code. To select cases, pass a case query:

```r
line_list <- retrieve_line_list(
    client, case_type_id,
    case_query = casedb_model$CaseQuery$new(
        case_type_id = case_type_id,
        filter = casedb_model$CompositeFilter$new(operator = "AND", filters = list(
            casedb_model$EqualsStringFilter$new(key = col_id, value = "x")
        )),
        datetime_range_filter = casedb_model$DatetimeRangeFilter$new(
            lower_bound = "2024-01-01T00:00:00Z"
        )
    ),
    concept_representation = "NAME"
)
```

- `case_query` selects the cases, for example with a content filter, case sets
  or a range of case dates. Its `case_type_id` must be the `case_type_id`
  argument. A content filter has column IDs as keys and works on the values the
  server stores (IDs for concepts, regions and organizations).
- `concept_representation`, `region_representation` and
  `organization_representation` are `"CODE"` (the default), `"NAME"` or `"ID"`.
  A value without a match stays an ID.
- A query that matches more cases than the server returns at once is retrieved in
  parts, split by case date within the query's date range. It stops with an error
  if more cases than that share one date.
- Attributes `col.<field>` hold the scalar fields of the case type columns, such
  as `col.id`, `col.label` and `col.min_value`. They have one value per data
  frame column, named by that column, with `NA` for `case_id`, `timed_at` and
  `count`, so `attr(line_list, "col.id")[["x"]]` is the ID of column `x`.
  Selecting rows with `head()` or `line_list[rows, ]` keeps these attributes;
  selecting columns, `subset()`, `merge()` and `cbind()` drop them.
- The in-memory demo server of `gen-epix-api` answers a query with a date range,
  including the split ones, with HTTP 500, because it cannot compare time-zoned
  dates with its case dates. Servers with an SQL database filter in the database
  and should not be affected.

## Changes from version 0.1

The old functions have no aliases.

| Old | New |
| --- | --- |
| `retrieve_user_me()` | `client$retrieve_own_user()` |
| `retrieve_own_permissions()` and the CaseDB retrievals | Client methods with the same names |
| `crud_*()` and `execute_crud_command()` | `client$crud()` |
| `casedb_case_set_crud_command()` and other constructors | `casedb_command$CaseSetCrudCommand$new()` |
| `login_with_client_credentials()` and `login_with_chromote()` | `create_client()` with settings or a token provider |

## Develop

The classes, enumerations, route catalog and documentation in `R/generated-*.R`
come from a `gen-epix-api` revision recorded in `inst/extdata/api-revision.txt`.
Never edit them by hand. The methods of the clients are in `R/*-client.R`, those
of the models in `R/base-members-*.R`.

With `gen-epix-api` (and its `.venv`) next to this repository:

```console
python tools/generate_from_api.py                  # regenerate from the recorded revision
python tools/generate_from_api.py --revision <ref>  # move to another revision
python tools/generate_from_api.py --check           # change nothing, report differences
```

The generator needs `roxygen2`; set `RSCRIPT` if `Rscript` is not on the `PATH`.

The `update-clients` skill in `.agents/skills` tells coding agents how to update
the package after changes in `gen-epix-api`.

## Test

```console
Rscript -e "testthat::test_local()"          # unit tests
python -m unittest discover -s tools/tests   # generator tests
```

The unit tests of `R/<name>.R` are in `tests/testthat/test-<name>.R`, and those
of `inst/templates/<name>.R` in `tests/testthat/test-template-<name>.R`, with
hyphens for underscores. Generated files, `base-members-helpers.R` and `utils.R`
need no test file of their own. Shared test setup goes in
`tests/testthat/helper-*.R`.

Before a pull request, also run the parity test, which compares the package with
`gen-epix-api`:

```console
Rscript -e "testthat::test_file('tests/integration/test-api-parity.R', stop_on_failure = TRUE)"
```

Two more tests in `tests/integration` run against a running CaseDB:
`test-stack.R` with `GEN_EPIX_RUN_INTEGRATION=true`, by default against the
`docker-compose.sql.idp.yml` stack of `gen-epix-api`, and
`test-clustering-stack.R`, which compares the clusters with the server tree.

In VS Code, the launch configurations `test.all`, `test.all.unit` and
`test.all.integration` run these tests, and `template.retrieve_line_list` starts
the line list template with the source of this repository.
