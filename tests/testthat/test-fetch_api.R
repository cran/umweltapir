test_that("fetch_by_query output type", {
  testthat::skip_if_offline()

  ozone_df <- fetch_by_query("organisation:/Land/Bayern/open.bydata AND Ozon")
  expect_s3_class(ozone_df, "tbl_df")
})

test_that("fetch_by_url output type", {
  testthat::skip_if_offline()

  ozone_df <- fetch_by_url(
    "https://md.umwelt.info/search/all?query=(Ozon)+AND+organisation%3A%2FLand%2FBayern%2Fopen.bydata"
  )
  expect_s3_class(ozone_df, "tbl_df")
})

test_that("fetch_by_url and fetch_by_query return consistent results", {
  testthat::skip_if_offline()

  df1 <- fetch_by_query("(Ozon) AND organisation:/Land/Bayern/open.bydata")
  df2 <- fetch_by_url(
    "https://md.umwelt.info/search/all?query=(Ozon)+AND+organisation%3A%2FLand%2FBayern%2Fopen.bydata"
  )

  expect_equal(df1, df2)
})

test_that("fetch_by_ids", {
  testthat::skip_if_offline()

  ids1 <- "uvk-be/-sen-uvk-umwelt-luft-luftqualitaet-"
  df1 <- fetch_by_ids(ids1)
  expect_s3_class(df1, "tbl_df")

  ids2 <- c(
    "uvk-be/-sen-uvk-umwelt-luft-luftqualitaet-",
    "lanuk-nrw/-publikationen-publikation-bericht-ueber-die-luftqualitaet-im-jahre-2014",
    "metaver-hb/7F0A29F5-ECBC-476D-9C99-DC1A6A8043D0"
  )
  df2 <- fetch_by_ids(ids2)
  expect_s3_class(df2, "tbl_df")
  expect_equal(dim(df2)[1], length(ids2))
})

test_that("fetch_facet_values ressource_type", {
  testthat::skip_if_offline()

  name <- "resource_type"
  expect_type(fetch_facet_values(name), "character")
})

test_that("fetch_facet_values error name", {
  testthat::skip_if_offline()

  name <- c("organisations", "types")
  expect_error(
    fetch_facet_values(name),
    "Names must be one of: type, topic, organisation, license, language and resource_type."
  )
})

test_that("fetch_facet_values language en", {
  testthat::skip_if_offline()

  name <- "type"
  expect_true(("/Agriculture" %in% fetch_facet_values(name, language = "en")))
})

test_that("fetch_facet_values multiple names", {
  testthat::skip_if_offline()

  name <- c("type", 'topic')
  result <- c(
    "/Tonaufnahmen",
    "/Luft/Klimaschutz und -wandel/Klimasensitivität"
  )
  expect_true(all(result %in% unlist(fetch_facet_values(name))))
})

test_that("fetch_by_url with single selected column", {
  testthat::skip_if_offline()

  url <- "https://md.umwelt.info/search/all?query=(Ozon)+AND+organisation%3A%2FLand%2FBayern%2Fopen.bydata"
  columns <- "id"
  expect_equal(colnames(fetch_by_url(url, columns)), columns)
})

test_that("fetch_by_url with multiple selected columns", {
  testthat::skip_if_offline()

  url <- "https://md.umwelt.info/search/all?query=(Ozon)+AND+organisation%3A%2FLand%2FBayern%2Fopen.bydata"
  columns <- c("id", "tags", "resources")
  expect_equal(colnames(fetch_by_url(url, columns)), columns)
})

test_that(".check_columns success", {
  testthat::skip_if_offline()

  # check for some columns
  columns <- c("id", "tags", "resources", "last_harvest")
  valid_colums <- .check_columns(columns)

  expect_equal(all(columns %in% valid_colums), TRUE)
})

test_that(".check_columns error", {
  testthat::skip_if_offline()

  columns <- c("id", "tags", "ressources", "last_harvest")

  expect_error(
    .check_columns(columns),
    regexp = "Invalid column(s): ressources",
    fixed = TRUE
  )
})

test_that(".get_column_req", {
  testthat::skip_if_offline()
  has_zstd <- arrow::codec_is_available("zstd")

  url <- "https://md.umwelt.info/search/all?query=Luftqualität"
  columns <- c("id", "tags", "resources")

  req <- httr2::request(url)
  if (has_zstd) {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc")
  } else {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc_no_zstd")
    message(
      "No local ZSTD compression is available. Uncompressed data is being requested instead."
    )
  }

  req <- .get_column_req(.check_columns(columns), req)

  if (has_zstd) {
    expect_equal(
      req$url,
      "https://md.umwelt.info/search/all?query=Luftqualit%C3%A4t&format=arrow_ipc&columns=id&columns=tags&columns=resources"
    )
  } else {
    expect_equal(
      req$url,
      "https://md.umwelt.info/search/all?query=Luftqualit%C3%A4t&format=arrow_ipc_no_zstd&columns=id&columns=tags&columns=resources"
    )
  }
})

test_that("correct unnesting", {
  testthat::skip_if_offline()
  has_zstd <- arrow::codec_is_available("zstd")

  url <- "https://md.umwelt.info/search/all?query=Luftqualität"
  columns <- c("source", "id", "regions", "organisations", "resources")

  req <- httr2::request(url)
  if (has_zstd) {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc")
  } else {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc_no_zstd")
    message(
      "No local ZSTD compression is available. Uncompressed data is being requested instead."
    )
  }

  req <- .get_column_req(.check_columns(columns), req)

  resp <- httr2::req_perform(req)
  raw_bytes <- httr2::resp_body_raw(resp)

  df <- as.data.frame(arrow::read_ipc_stream(raw_bytes)) |>
    tidyr::unnest("organisations", names_sep = "_")

  expect_type(df$organisations_label, "character")
})

test_that("unnest_and:filter empty tibble error", {
  testthat::skip_if_offline()

  url <- "https://md.umwelt.info/search/all?query=(Ozon)+AND+organisation%3A%2FLand%2FBayern%2Fopen.bydata"
  results <- fetch_by_url(url, columns = "resource_only")

  expect_error(
    unnest_and_filter(
      results,
      formats = c("MicrosoftExcelSpreadsheet", "Csv"),
      description_regex = "Ozon"
    ),
    regexp = "Empty data tibble",
    fixed = TRUE
  )
})

test_that("check wikidata ids", {
  testthat::skip_if_offline()
  has_zstd <- arrow::codec_is_available("zstd")

  url <- "https://md.umwelt.info/search/all?query=Luftqualität"
  columns <- c("source", "id", "regions", "organisations", "resources")

  req <- httr2::request(url)
  if (has_zstd) {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc")
  } else {
    req <- req |>
      httr2::req_url_query(format = "arrow_ipc_no_zstd")
    message(
      "No local ZSTD compression is available. Uncompressed data is being requested instead."
    )
  }

  req <- .get_column_req(.check_columns(columns), req)

  resp <- httr2::req_perform(req)
  raw_bytes <- httr2::resp_body_raw(resp)

  df <- as.data.frame(arrow::read_ipc_stream(raw_bytes)) |>
    tidyr::unnest("organisations", names_sep = "_")

  expect_type(df$organisations_wikidata_id, "double")
})

test_that("fetch_by_query sampling_fraction", {
  testthat::skip_if_offline()

  freq <- 0.25
  ozone_df <- fetch_by_query("organisation:/Land/Bayern/LfU AND Ozon")
  ozone_df_small <- fetch_by_query(
    "organisation:/Land/Bayern/LfU AND Ozon",
    sampling_fraction = freq
  )
  expect_equal((dim(ozone_df_small)[1] < dim(ozone_df)[1]), TRUE)
})

test_that("fetch_by_query all samling_fraction", {
  testthat::skip_if_offline()

  freq <- 0.00001
  resp <- httr2::request("https://md.umwelt.info/counts/now") |>
    httr2::req_headers(Accept = "application/json") |>
    httr2::req_perform() |>
    httr2::resp_body_string()

  count <- jsonlite::stream_in(
    textConnection(resp, encoding = "UTF-8"),
    verbose = FALSE
  )$datasets
  results <- fetch_by_query("*", sampling_fraction = freq)
  expect_equal(dim(results)[1] < count, TRUE)
})

test_that("fetch_by_url samling_fraction", {
  testthat::skip_if_offline()

  freq <- 0.25
  ozone_df <- fetch_by_url(
    "https://md.umwelt.info/search/all?format=arrow_ipc&query=organisation%3A%2FLand%2FBayern%2FLfU%20AND%20Ozon%0A&language=de"
  )
  ozone_df_small <- fetch_by_url(
    "https://md.umwelt.info/search/all?format=arrow_ipc&query=organisation%3A%2FLand%2FBayern%2FLfU%20AND%20Ozon%0A&language=de",
    sampling_fraction = freq
  )
  expect_equal((dim(ozone_df_small)[1] < dim(ozone_df)[1]), TRUE)
})
