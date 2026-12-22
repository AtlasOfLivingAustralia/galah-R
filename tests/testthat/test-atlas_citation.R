test_that("`atlas_citation()` shows DOI for dataset that has one", {
  df <- data.frame()
  attr(df, "doi") <- "test-doi"
  x <- atlas_citation(df) |>
    suppressWarnings()
  expect_equal(x,
               c("The supplied DOI was not recognized.",
                 i = "Please consider checking the atlas in question for their citation guidelines"))
})

test_that("`atlas_citation()` returns an error when no DOI exists", {
  data <- data.frame()
  atlas_citation(data) |>
    expect_warning()
  x <- atlas_citation(data) |>
    suppressWarnings()
  expect_equal(x,
               c(
                 "This dataset does not have any citation information attached.",
                 i = "Please consider checking the atlas in question for their citation guidelines"
               ))
})

test_that("`atlas_citation()` attributes ALA DOIs correctly", {
  df <- data.frame()
  attr(df, "doi") <- "https://doi.org/10.26197/ala.68d1695a-83dd-45bf-88a5-7b65e7fc1553"
  citation <- atlas_citation(df) |>
    suppressMessages()
  stringr::str_detect(citation, "Atlas of Living Australia") |>
    any() |>
    expect_true()
})

test_that("`atlas_citation()` attributes GBIF DOIs correctly", {
  df <- data.frame()
  attr(df, "doi") <- "10.15468/dl.randomstring"
  citation <- atlas_citation(df) |>
    suppressMessages()
  stringr::str_detect(citation, "GBIF Occurrence Download") |>
    any() |>
    expect_true()
})

test_that("`atlas_citation()` works on a real download", {
  skip_galah()
  galah_config(email = "ala4r@ala.org.au")
  x <- galah_call() |>
    identify("Heleioporus") |>
    filter(year == 2022) |>
    quiet_collect()
  text_out <- atlas_citation(x) |>
    suppressMessages()
  # test formatting is broadly correct
  stringr::str_detect(text_out, "^The citation for this dataset is:") |>
    any() |>
    expect_true()
  stringr::str_detect(text_out, "Please consider citing R & galah") |>
    any() |>
    expect_true()
  # test that reference to galah is the current version
  galah_version <- utils::packageDescription("galah")[["Version"]]
  stringr::str_detect(text_out, galah_version) |>
    any() |>
    expect_true()
})
