quiet_print <- purrr::quietly(print.occurrences_glimpse)

test_that("`describe()` errors for types other than `occurrences`", {
  galah_call(type = "species") |>
    glimpse() |>
    capture() |>
    expect_warning(label = "`glimpse()` is only supported for `type` \"occurrences\": skipping")
})

test_that("`glimpse()` returns the correct object class", {
  skip_galah()
  x <- galah_call() |>
    filter(year == 2025) |>
    glimpse() |>
    collect()
  expect_s3_class(x, c("occurrences_glimpse", "tbl_df", "tbl", "data.frame"))
  expect_equal(nrow(x), 3) # number of rows in the tibble
  x_print <- strsplit(quiet_print(x)$output, "\n")[[1]] # print statement
  expect_equal(length(x_print), 10)
  # expect_equal(ncol(x), length(default_columns())) # FIXME: issue with ID/recordID
})

test_that("`glimpse()` works with `select()` to decrease number of columns", {
  skip_galah()
  x <- galah_call() |>
    filter(year == 2025) |>
    select(eventDate, decimalLatitude, year) |>
    glimpse() |>
    collect()
  expect_s3_class(x, c("occurrences_glimpse", "tbl_df", "tbl", "data.frame"))
  expect_equal(nrow(x), 3)
  x_print <- strsplit(quiet_print(x)$output, "\n")[[1]]
  expect_equal(length(x_print), 5)
  # ensure all three fields are present
  stringr::str_detect(x_print,
                      "^\\$ (eventDate|decimalLatitude|year)") |>
    which() |>
    length() |>
    expect_equal(3)
})

test_that("`glimpse()` works with `select()` to increase number of columns", {
  skip_galah()
  x <- galah_call() |>
    filter(year == 1900,
           basisOfRecord == "PRESERVED_SPECIMEN") |>
    select(userAssertions, assertionUserId, # user assertions
           coordinatePrecision, dataGeneralizations, # spatial precision
           collectionUid, collectionName, # collections
           starts_with("verbatim"), # provided info
           group = c("basic", "assertions") # > 1 groups
    ) |>
    glimpse() |>
    collect() |>
    skip_unavailable()
  expect_s3_class(x, c("occurrences_glimpse", "tbl_df", "tbl", "data.frame"))
  expect_equal(nrow(x), 3)
  x_print <- strsplit(quiet_print(x)$output, "\n")[[1]]
  expect_gte(length(x_print), 10) # i.e. more than 10 fields returned
  # ensure some specific fields are present
  stringr::str_detect(x_print,
                      "^\\$ (eventDate|decimalLatitude|collectionName)") |>
    which() |>
    length() |>
    expect_equal(3)
})

rm(quiet_print)