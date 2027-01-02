test_that("filters match values, columns and rows", {
    filter <- common_EqualsStringFilter$new(key = "a", value = "x")
    expect_true(filter$match_value("x"))
    expect_false(filter$match_value(NULL))
    expect_equal(filter$match_column(c("x", NA, "y")), c(TRUE, FALSE, FALSE))
    expect_equal(filter$filter_column(c("x", "y", "x")), c("x", "x"))
    rows <- list(list(a = "x"), list(a = "y"), list(b = "x"))
    expect_equal(filter$match_rows(rows), c(TRUE, FALSE, FALSE))
    expect_equal(filter$filter_rows(rows), rows[1L])
    expect_true(filter$match_row(list(a = "X"), map_fn = tolower))
    expect_false(filter$is_composite)
    expect_equal(filter$set_key(toupper)$get_key(), "A")

    exists <- common_ExistsFilter$new(key = "a")
    expect_equal(exists$match_column(c(1, NA)), c(TRUE, FALSE))
    expect_equal(exists$match_rows(list(list(a = 1), list())), c(TRUE, FALSE))
    none <- common_NoFilter$new(invert = TRUE)
    expect_false(none$match_value(1) || none$match_row(list()))
    expect_equal(none$filter_column(1:3), integer())
    expect_equal(none$filter_rows(list(list())), list())
    expect_equal(none$match_rows(list(1, 2)), c(FALSE, FALSE))

    composite <- common_CompositeFilter$new(
        operator = "AND",
        filters = list(
            common_NumberRangeFilter$new(key = "n", lower_bound = 1, upper_bound = 3),
            common_CompositeFilter$new(operator = "NOT", filters = list(
                common_EqualsStringFilter$new(key = "a", value = "x")
            ))
        )
    )
    rows <- list(list(n = 2, a = "y"), list(n = 2, a = "x"), list(n = 3, a = "y"))
    expect_true(composite$is_composite)
    expect_equal(composite$match_rows(rows), c(TRUE, FALSE, FALSE))
    expect_equal(composite$filter_rows(rows), rows[1L])
    expect_true(composite$match_row(rows[[1L]], map_fn = list(n = function(x) x)))
    expect_equal(composite$get_depth(), 2L)
    expect_equal(composite$get_keys(), c("n", "a"))
    composite$set_keys(list(n = "m"))
    expect_equal(composite$get_keys(), c("m", "a"))

    partial <- common_PartialDateRangeFilter$new(
        key = "d", lower_bound = "2024-Q2", upper_bound = "2024-W30"
    )
    expect_equal(partial$match_column(c("2024-05", "2024-03-31", "2024-08")), c(TRUE, FALSE, FALSE))
    expect_equal(
        format(common_PartialDateRangeFilter$fromisoformat("2024-01-02"), "%d", tz = "UTC"), "02"
    )
})

test_that("range filters do not compare values of another type", {
    numbers <- common_NumberRangeFilter$new(lower_bound = 1, upper_bound = 10)
    expect_true(numbers$match_value(5L))
    expect_error(numbers$match_value("5"), "string value with a number bound")
    expect_true(numbers$match_value("5", map_fn = as.numeric))

    times <- common_DatetimeRangeFilter$new(lower_bound = "2024-01-05T12:00:00Z")
    expect_error(times$match_value("2024-01-05T13:00:00Z"), "datetime bound")
    expect_error(times$match_value(as.Date("2024-01-06")), "date value")
    expect_true(times$match_value(as.POSIXct("2024-01-05 13:00:00", tz = "UTC")))

    dates <- common_DateRangeFilter$new(upper_bound = "2024-01-05")
    expect_error(dates$match_value("2024-01-01"), "string value with a date bound")
    expect_true(dates$match_value(as.Date("2024-01-01")))

    expect_false(
        common_NumberRangeFilter$new(lower_bound = 2, upper_bound = 2)$match_value("2")
    )
})

test_that("set filters match only members of the same type", {
    numbers <- common_NumberSetFilter$new(members = c(1, 2))
    expect_true(numbers$match_value(2L))
    expect_false(numbers$match_value("1"))
    hashable <- common_HashableSetFilter$new(members = list(1L, "b"))
    expect_equal(
        c(hashable$match_value(1), hashable$match_value("1"), hashable$match_value("b")),
        c(TRUE, FALSE, TRUE)
    )
    ids <- common_UuidSetFilter$new(members = list(ID))
    expect_equal(c(ids$match_value(ID), ids$match_value(ID2)), c(TRUE, FALSE))
})

test_that("string filters only match strings", {
    strings <- function(case_sensitive) {
        common_StringSetFilter$new(members = "1", case_sensitive = case_sensitive)
    }
    expect_false(strings(TRUE)$match_value(1))
    expect_error(strings(FALSE)$match_value(1), "cannot match a number")
    expect_true(strings(FALSE)$match_value(factor("1")))
    expect_error(
        common_ContainsStringFilter$new(value = "1")$match_value(12), "cannot match a number"
    )
    expect_error(
        common_RegexFilter$new(pattern = "1")$match_value(12), "cannot match a number"
    )
    expect_error(
        common_PartialDateRangeFilter$new(lower_bound = "2024")$match_value(2025),
        "cannot match a number"
    )
})
