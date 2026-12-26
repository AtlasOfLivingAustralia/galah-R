test_that("`collapse()` creates a query object for type = `'occurrences-count'`", {
  skip_galah()
  x <- request_data() |>
    filter(year == 2010) |>
    count() |>
    collapse()
  expect_s3_class(x, "query")
  expect_equal(x$type, "data/occurrences-count")
})

test_that("count() |> collect() works with no arguments", {
  skip_galah()
  x <- galah_call() |>
    count() |>
    collect()
  expect_tibble(x)
  expect_gt(x$count, 0)
})

test_that("count()` works with long `filter()` requests without failing", {
  skip_galah()
  x <- galah_call() |>
    filter(basisOfRecord != "FOSSIL_SPECIMEN", # no fossils
           contentTypes != "Environmental DNA",
           decimalLatitude != 0,   # no points defaulting to zero-zero
           decimalLongitude != 0,
           occurrenceStatus != "ABSENT", # exclude observations of missingness
           year > 1700,                   # remove very early records
           -(degreeOfEstablishment %in% c("cultivated", "captive")),  # introduced species
           -(identificationVerificationStatus %in% c("verification required", "needs_id")) # uncertain cit sci records
          ) |>
    count() |>
    collect()
  expect_tibble(x)
  expect_gt(x$count, 0)
})

test_that("`identify()` reduces the number of records returned by `count()`", {
  skip_galah()
  counts_all <- galah_call() |>
    count() |>
    collect()
  counts_mammals <- galah_call() |>
    identify("Perameles") |>
    count() |>
    collect()
  expect_tibble(counts_all)
  expect_tibble(counts_mammals)
  expect_type(counts_mammals$count, "integer")
  expect_true(counts_mammals$count < counts_all$count)
})

test_that("`filter()` works with dates", {
  skip_galah()
  x <- galah_call() |>
    filter(species == "Cacatua galerita",
           eventDate >= "2023-01-07T00:00:00Z", 
           eventDate < "2023-01-08T00:00:00Z") |>
    count() |>
    collect()
  expect_tibble(x)
  expect_type(x$count, "integer")
})

test_that("`count(year)` groups by `year`", {
  skip_galah()
  x <- galah_call() |>
    filter(year >= 2015) |>
    count(year) |>
    quiet_collect()
  expect_tibble(x)
  expect_true(all(diff(x$count) < 0))
  expect_true(nrow(x) > 7)
  expect_true(all(x$year >= 2015))
  expect_equal(ncol(x), 2)
  expect_equal(colnames(x), c("year", "count"))
})

test_that("`count()` handles multiple variables", {
  skip_galah()
  x <- galah_call() |>
    filter(year >= 2021,
           month >= 10) |>
    count(year, month, basisOfRecord) |>
    collect()
  expect_tibble(x)
  expect_equal(names(x),
               c("year", "month", "basisOfRecord", "basisOfRecord_label", "count"))
  expect_true(all(x$year >= 2021))
})

test_that("`count()` handles 'species' as a 'group by' variable", {
  skip_galah()
  x <- galah_call() |>
    filter(year > 2020) |>
    identify("Perameles") |>
    group_by(species, year) |>
    count() |>
    collect()
  expect_tibble(x)
  expect_true(all(names(x) %in% c("species", "year", "count")))
  expect_true(all(x$year > 2020))
  expect_true(all(grepl("^Perameles", x$species)))
})

test_that("`count()` handles 'taxonConceptID' as a 'group by' variable", {
  skip_galah()
  x <- galah_call() |>
    identify("Perameles") |>
    filter(year >= 2015) |>
    group_by(taxonConceptID, year) |>
    count() |>
    collect()
  expect_tibble(x)
  expect_equal(names(x),
               c("taxonConceptID", "year", "count"))
  expect_true(all(x$year >= 2015))
})

test_that("`count()` handles 'speciesID' as a 'group by' variable", {
  skip_galah()
  x <- galah_call() |>
    filter(year == 1900,
           genus == "Crinia") |> 
    count(speciesID) |>
    collect()
  expect_tibble(x)
  expect_equal(names(x),
               c("speciesID", "count"))
})

# test added to address Issue #265
test_that("`count()` handles `identify()` in combination with `OR` statements in `filter()`", {
  skip_galah()
  regions <- c("Dampierland","Wet Tropics")
  x <- galah_call() |>
    identify("Squamata") |>
    filter(cl1048 %in% regions) |>
    group_by(cl1048) |>
    count() |>
    collect()
  expect_tibble(x)
  expect_equal(nrow(x), 2)
  expect_true(all(regions %in% x$cl1048))
  expect_true(all(x$count > 0))
})

test_that("`count()` returns same result with filter using `,` and `&`", {
  skip_galah()
  count_comma <- galah_call() |>
    filter(year >= 2010, year < 2020) |>
    count() |>
    collect()
  count_and <- galah_call() |>
    filter(year >= 2010 & year < 2020) |>
    count() |>
    collect()
  expect_tibble(count_comma)
  expect_tibble(count_and)
  expect_equal(count_comma, count_and)
})

test_that("`count()` filters correctly with galah_geolocate/galah_polygon", {
  skip_galah()
  wkt <- "POLYGON ((146.5425 -42.63203, 146.8312 -43.13203, 147.4085 -43.13203, 147.6972 -42.63203, 147.4085 -42.13203, 146.8312 -42.13203, 146.5425 -42.63203))" |>
    sf::st_as_sfc()
  base_query <- galah_call() |>
    identify("Perameles") |>
    filter(year >= 2020) |>
    count()
  counts <- base_query |> collect()
  counts_filtered <- base_query |>
    geolocate(wkt) |>
    quiet_collect()
  expect_tibble(counts_filtered)
  count_1 <- counts_filtered$count[1]
  count_2 <- counts$count[1]
  expect_lt(count_1, count_2)
})

test_that("`count()` filters correctly with galah_geolocate/galah_bbox/galah_radius", {
  skip_galah()
  wkt <- "POLYGON ((146.5425 -42.63203, 146.8312 -43.13203, 147.4085 -43.13203, 147.6972 -42.63203, 147.4085 -42.13203, 146.8312 -42.13203, 146.5425 -42.63203))" |>
    sf::st_as_sfc()
  base_query <- galah_call() |>
    identify("Perameles") |>
    filter(year >= 2020) |>
    count()
  counts <- base_query |>  collect()
  counts_filtered <- base_query |>
    geolocate(wkt, type = "bbox") |>
    quiet_collect()
  counts_filtered_radius <- base_query |>
    geolocate(lon = 147,
              lat = -42.9,
              radius = 20, 
              type = "radius") |>
    quiet_collect()
  expect_tibble(counts_filtered)
  expect_tibble(counts_filtered_radius)
  count_1 <- counts_filtered$count[1]
  count_2 <- counts$count[1]
  count_3 <- counts_filtered_radius$count[1]
  expect_lt(count_1, count_2, count_3)
})

test_that("species counts request exact facet totals, including within groups", {
  request <- galah_call(type = "species", from = "Australia")
  ungrouped <- request |> count() |> collapse()
  params <- httr2::url_parse(ungrouped$url$url)$query
  expect_equal(params$facets, "speciesID")
  expect_equal(params$flimit, "-1")

  # Supply the grouping values without calling the atlas.
  local_mocked_bindings(query_API = function(.query, ...){
    list(list(count = 2L, fieldResult = list(
      list(label = "2020", i18nCode = "year.2020", count = 5L, fq = "year:2020"),
      list(label = "2021", i18nCode = "year.2021", count = 3L, fq = "year:2021")
    )))
  })
  grouped <- request |> group_by(year) |> count() |> collapse()
  expect_equal(grouped$url$year, c("2020", "2021"))
  for(url in grouped$url$url){
    params <- httr2::url_parse(url)$query
    expect_equal(params$facets, "speciesID")
    expect_equal(params$flimit, "-1")
  }
})

test_that("a single group with no matching species keeps its label and counts zero", {
  local_mocked_bindings(query_API = function(...) list(list()))
  query <- list(url = tibble::tibble(year = "2020", url = "example"))
  expect_identical(collect_species_count(query),
                   tibble::tibble(year = "2020", count = 0L))
})

test_that("`count()` returns species counts", {
  skip_galah()
  count_species <- galah_call(type = "species") |>
    count() |>
    collect()
  count_records <- galah_call() |>
    count() |>
    collect()
  expect_tibble(count_species)
  expect_type(count_species$count, "integer")
  expect_gt(count_species$count, 0)
  expect_lt(count_species$count, count_records$count)
})

test_that("species counts work with group_by()", {
  skip_galah()
  count_species <- galah_call(type = "species") |>
    identify("Crinia") |>
    filter(year >= 2020) |>
    group_by(year) |>
    arrange(year) |>
    count() |>
    collect()
  count_records <- galah_call() |>
    identify("Crinia") |>
    filter(year >= 2020) |>
    group_by(year) |>
    arrange(year) |>
    count() |>
    collect()
  expect_tibble(count_species)
  expect_type(count_species$count, "integer")
  expect_gte(nrow(count_species), 4)
  expect_true(all(count_species$count > 0))
  expect_true(all(count_species$count < 50))
  expect_true(all(count_records$year == count_species$year))
  expect_true(all(count_records$count >= count_species$count))
})

test_that("order of `group_by()` doesn't affect result in `count()", {
  # This is a test for Issue #198 raised by @shandiya
  # https://github.com/AtlasOfLivingAustralia/galah-R/issues/198
  skip_galah()
  reg <- c("Gibson Desert", 
           "Little Sandy Desert", 
           "Southern Volcanic Plain",
           "Flinders Lofty Block")
  # IBRA then year (with no limit)
  ibra_year <- galah_call() |> 
    filter(cl1048 == reg, 
           year >= 1971,
           year <= 2020) |> 
    group_by(cl1048, year) |>
    arrange(desc(count)) |>
    count() |>
    collect()
  year_ibra <- galah_call() |> 
    filter(cl1048 == reg, 
           year >= 1971,
           year <= 2020) |> 
    group_by(year, cl1048) |> 
    arrange(desc(count)) |>
    count() |>
    collect()
  # we expect these two tibbles to have the same colnames,
  # but in a different order (respecting user-supplied info)
  expect_true(all(colnames(ibra_year) %in% c("year", "cl1048", "count")))
  expect_true(all(colnames(year_ibra) %in% c("year", "cl1048", "count")))
  expect_false(all(colnames(year_ibra) == colnames(ibra_year)))
  # we also expect them to have the same number of rows, and the same total
  expect_equal(nrow(ibra_year), nrow(year_ibra))
  expect_equal(sum(ibra_year$count), sum(year_ibra$count))
})

test_that("`group_by()` works when > 1 `filter()`", {
  skip_galah()
  chosen_species <- c("Eolophus roseicapilla", "Platycercus elegans")
  x <- request_data() |>
    filter(species == chosen_species) |>
    group_by(species) |>
    count() |>
    collect()
  expect_tibble(x)
  expect_equal(x$species, chosen_species)
  expect_equal(colnames(x), c("species", "count"))
  expect_equal(nrow(x), 2)
  # previously, adding an additional field (`year` below) removed one species from resulting tibble
  y <- request_data() |>
    filter(species == chosen_species,
           year == 2023) |>
    group_by(species) |>
    count() |>
    collect()
  expect_tibble(y)
  expect_equal(y$species, chosen_species)
  expect_equal(colnames(y), c("species", "count"))
  expect_equal(nrow(y), 2)
  expect_true(all(x$count > y$count)) # extra filter
  # compare to different syntax
  z <- galah_call() |>
    galah_filter(species == c("Eolophus roseicapilla", "Platycercus elegans"),
                 year == 2023) |>
    galah_group_by(species) |>
    atlas_counts()
  expect_equal(y, z)
})

test_that("`select()` works for count queries", {
  skip_galah()
  x <- galah_call() |>
    filter(year == 2024,
           genus == "Crinia") |>
    count(speciesID) |>
    select(dplyr::everything()) |>
    collect()
  expect_tibble(x)
  expect_gte(ncol(x), 4) # traditionally this was only two cols
})

test_that("user assertion fields return data", {
  skip_galah()

  x <- galah_call() |>
    count(userAssertions) |>
    collect()
  expect_tibble(x)
  expect_equal(colnames(x),
               c("userAssertions", "userAssertions_label", "count"))
  
  y <- galah_call() |>
    count(assertionUserId) |>
    slice_head(n = 5) |>
    collect()
  expect_tibble(y)
  expect_lte(nrow(y), 5) # can sometimes be lower, e.g. if ALA is doing maintenance
  expect_equal(colnames(y),
               c("assertionUserId", "assertionUserId_label", "count"))
})

## BELOW HERE TESTS WILL FAIL

# capture_requests("count_piped_2", {
#   test_that("`atlas_counts()` ignores superfluous piped arguments", {
# counts <- galah_call() |>
#   filter(year >= 2018) |>
#   group_by(year) |>
#   galah_down_to(species) |>
#   select(taxonConceptID) |>
#   count()
#     expect_tibble(counts)
#     expect_equal(names(counts), c("year", "count"))
#     expect_gt(nrow(counts), 0)
#   })
# })