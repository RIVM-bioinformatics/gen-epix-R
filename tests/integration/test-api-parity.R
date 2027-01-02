# Parity of gen-epix-R with gen-epix-api. Run it by hand during development and
# for each pull request, from the repository root:
#
#   Rscript -e "testthat::test_file('tests/integration/test-api-parity.R', stop_on_failure = TRUE)"
#
# It needs gen-epix-api with its .venv in the same parent folder as this
# repository. Without them, it gives a warning and skips all checks. The
# exception lists (renamed and left out members) are in tools/api_probe.py.

library(testthat)

find_root <- function(path = normalizePath(getwd())) {
    while (!file.exists(file.path(path, "DESCRIPTION"))) {
        parent <- dirname(path)
        if (parent == path) stop("Run this test inside the gen-epix-R repository.")
        path <- parent
    }
    path
}

repo_root <- find_root()
api_root <- file.path(dirname(repo_root), "gen-epix-api")
api_python <- Filter(
    file.exists,
    file.path(api_root, ".venv", c("Scripts/python.exe", "bin/python"))
)
available <- dir.exists(file.path(api_root, "gen_epix")) && length(api_python) > 0

run_generator <- function(description_file) {
    rscript <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
    arguments <- c(
        shQuote(file.path(repo_root, "tools", "generate_from_api.py")),
        "--check",
        "--api-root", shQuote(api_root),
        "--description", shQuote(description_file)
    )
    withr::with_envvar(
        c(
            RSCRIPT = file.path(R.home("bin"), rscript),
            R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
            PYTHONDONTWRITEBYTECODE = "1"
        ),
        suppressWarnings(system2(api_python[[1]], arguments, stdout = TRUE, stderr = TRUE))
    )
}

squash <- function(text) gsub("[[:space:]]+", "", text)

# All text of an Rd page without white space.
rd_page_text <- function(name) {
    path <- file.path(repo_root, "man", paste0(name, ".Rd"))
    if (!file.exists(path)) {
        return(NULL)
    }
    leaves <- function(node) {
        if (is.character(node)) {
            if (identical(attr(node, "Rd_tag"), "COMMENT")) "" else node
        } else {
            unlist(lapply(node, leaves))
        }
    }
    squash(paste(leaves(tools::parse_Rd(path, encoding = "UTF-8")), collapse = ""))
}

# The documentation texts (a named list) that are not in the Rd page.
missing_texts <- function(page, texts) {
    texts <- texts[!vapply(texts, is.null, logical(1))]
    if (length(texts) == 0) {
        return(character())
    }
    content <- rd_page_text(page)
    if (is.null(content)) {
        return(paste0(page, ".Rd is missing"))
    }
    found <- vapply(texts, function(text) grepl(squash(text), content, fixed = TRUE), logical(1))
    if (all(found)) character() else paste0(page, ".Rd: ", names(texts)[!found])
}

expect_none <- function(problems) {
    shown <- paste(utils::head(problems, 20), collapse = "\n  ")
    expect(
        length(problems) == 0,
        sprintf("%d differences:\n  %s", length(problems), shown)
    )
}

# Public member names of an R6 generator and of the generators that it inherits.
member_names <- function(generator) {
    found <- character()
    while (!is.null(generator)) {
        found <- c(found, names(generator$public_methods), names(generator$active))
        generator <- generator$get_inherit()
    }
    found
}

named_field <- function(entries, field, labels) {
    stats::setNames(lapply(entries, function(entry) entry[[field]]), labels)
}

if (!available) {
    test_that("gen-epix-R is equal to gen-epix-api", {
        warning("Parity not checked: gen-epix-api or its .venv is missing at ", api_root)
        skip("gen-epix-api or its .venv is missing")
    })
} else {
    pkgload::load_all(repo_root, export_all = TRUE, helpers = FALSE, quiet = TRUE)
    namespace <- asNamespace("genepixR")
    description_file <- tempfile(fileext = ".json")
    output <- run_generator(description_file)
    if (!file.exists(description_file)) {
        stop("The generator failed:\n", paste(output, collapse = "\n"))
    }
    description <- jsonlite::fromJSON(description_file, simplifyVector = FALSE)

    test_that("the generated files agree with the recorded revision", {
        expect_none(if (is.null(attr(output, "status"))) character() else output)
    })

    test_that("the exception lists of the probe apply to the source", {
        expect_none(unlist(description$unused_exceptions))
    })

    for (client in names(description$clients)) {
        test_that(paste(client, "has the methods of the Python client"), {
            generator <- namespace[[client]]
            if (!R6::is.R6Class(generator)) {
                fail(paste(client, "is not defined"))
            } else {
                actual <- setdiff(
                    c(names(generator$public_methods), names(generator$active)),
                    c("initialize", "clone", "print", names(description$excluded_methods))
                )
                expected <- vapply(description$clients[[client]], `[[`, "", "r_name")
                expect_setequal(actual, expected)
            }
        })
    }

    test_that("the models, commands, fields and enumerations are equal", {
        problems <- character()
        for (entry in description$classes) {
            generator <- namespace[[entry$rname]]
            if (is.null(generator)) {
                problems <- c(problems, paste("missing class", entry$rname))
                next
            }
            fields <- generator$field_specs
            expected <- vapply(entry$fields, `[[`, "", "name")
            required <- expected[vapply(entry$fields, `[[`, TRUE, "required")]
            actual_required <- names(Filter(function(spec) isTRUE(spec$required), fields))
            if (!setequal(names(fields), expected) || !setequal(actual_required, required)) {
                problems <- c(problems, paste("different fields:", entry$rname))
            }
        }
        for (app in names(description$namespaces)) {
            for (kind in c("model", "command", "enum")) {
                actual <- names(namespace[[paste0(app, "_", kind)]])
                expected <- names(description$namespaces[[app]][[kind]])
                if (!setequal(actual, expected)) {
                    problems <- c(problems, paste("different names in", paste0(app, "_", kind)))
                }
            }
        }
        for (enum in description$enums) {
            values <- namespace[[paste0(enum$app, "_enum")]][[enum$name]]
            if (!is.null(values) && !identical(unname(values), unlist(enum$values))) {
                problems <- c(problems, paste("different values:", enum$rname))
            }
        }
        expect_none(problems)
    })

    test_that("the models have the methods and computed fields of the Python models", {
        problems <- character()
        for (entry in description$classes) {
            generator <- namespace[[entry$rname]]
            if (length(entry$members) == 0 || is.null(generator)) next
            actual <- member_names(generator)
            for (member in entry$members) {
                found <- if (member$kind %in% c("classmethod", "staticmethod")) {
                    is.function(generator[[member$name]])
                } else {
                    member$name %in% actual
                }
                if (!found) {
                    problems <- c(problems, paste0(entry$rname, "$", member$name))
                }
            }
        }
        expect_none(problems)
    })

    test_that("the class documentation has the Python docstrings", {
        problems <- character()
        for (entry in description$classes) {
            page <- if (entry$kind == "crud_command") {
                paste0(entry$app, "_crud_commands")
            } else {
                entry$rname
            }
            texts <- c(
                stats::setNames(list(entry$doc), entry$name),
                named_field(
                    entry$fields, "description",
                    vapply(entry$fields, function(x) paste0(entry$name, ".", x$name), "")
                ),
                named_field(
                    entry$members, "doc",
                    vapply(entry$members, function(x) paste0(entry$name, "$", x$name), "")
                )
            )
            problems <- c(problems, missing_texts(page, texts))
        }
        enum_docs <- named_field(
            description$enums, "doc", vapply(description$enums, `[[`, "", "rname")
        )
        for (app in names(description$namespaces)) {
            enum_names <- unlist(description$namespaces[[app]]$enum)
            problems <- c(problems, missing_texts(paste0(app, "_enum"), enum_docs[enum_names]))
        }
        expect_none(problems)
    })

    for (client in names(description$clients)) {
        test_that(paste(client, "documents the Python docstrings"), {
            generator <- namespace[[client]]
            skip_if_not(R6::is.R6Class(generator), paste(client, "is not defined"))
            methods <- Filter(
                function(method) method$r_name %in% names(generator$public_methods),
                description$clients[[client]]
            )
            texts <- named_field(methods, "doc", vapply(methods, `[[`, "", "r_name"))
            expect_none(missing_texts(client, texts))
        })
    }
}
