
#.......................................................................................
# The functions that contact the Planet Mosaics API are tested with saved responses
# (see the 'helper-mock_api.R' file), never with the API itself.
#.......................................................................................


testthat::test_that("the check of the HTTP status accepts a successful response and explains a refused API key", {

  url_key = "https://api.planet.com/basemaps/v1/mosaics?api_key=SECRETKEY"

  testthat::expect_null(planet_api_check_status(status_code = 200, url = url_key))

  for (status in c(401, 403)) {

    msg = tryCatch(planet_api_check_status(status_code = status, url = url_key), error = function(e) conditionMessage(e))

    testthat::expect_match(msg, "did not accept the API key", fixed = TRUE)
    testthat::expect_match(msg, as.character(status), fixed = TRUE)
    testthat::expect_match(msg, "Tropical Forest Observatory", fixed = TRUE)
    testthat::expect_match(msg, "March 2025", fixed = TRUE)
    testthat::expect_false(grepl("SECRETKEY", msg, fixed = TRUE))                   # the API key of the URL is not shown
  }

  msg = tryCatch(planet_api_check_status(status_code = 500, url = url_key), error = function(e) conditionMessage(e))

  testthat::expect_match(msg, "HTTP status 500", fixed = TRUE)
  testthat::expect_false(grepl("SECRETKEY", msg, fixed = TRUE))
})


testthat::test_that("a missing or empty API key gives an error before any request is made", {

  testthat::expect_error(planet_api_get(url = "https://api.planet.com/basemaps/v1/mosaics", planet_api_key = ""), "planet_api_key")
  testthat::expect_error(planet_api_get(url = "https://api.planet.com/basemaps/v1/mosaics", planet_api_key = NA_character_), "planet_api_key")
  testthat::expect_error(planet_api_get(url = "https://api.planet.com/basemaps/v1/mosaics", planet_api_key = NULL), "planet_api_key")
  testthat::expect_error(planet_api_get(url = "https://api.planet.com/basemaps/v1/mosaics", planet_api_key = c("a", "b")), "planet_api_key")
})


testthat::test_that("the 'nicfi_mosaics()' function returns the mosaics of all pages of the response", {

  pages = mock_mosaic_pages()
  requested = character(0)

  testthat::local_mocked_bindings(planet_api_get = function(url, planet_api_key) {
    requested <<- c(requested, url)
    pages[[url]]
  })

  res_m = nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key", type = "monthly")
  res_b = nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key", type = "bi_annually")

  testthat::expect_identical(requested, rep(names(pages), 2))                      # both pages are requested, each once
  testthat::expect_identical(res_m$dtbl_mosaic$id, c("id-2", "id-3", "id-5"))      # 1 mosaic of the first and 2 of the second page
  testthat::expect_identical(res_b$dtbl_mosaic$id, c("id-1", "id-4"))
  testthat::expect_true(all(res_m$dtbl_mosaic$type == "monthly") & all(res_b$dtbl_mosaic$type == "bi_annually"))
  testthat::expect_identical(res_m$dtbl_mosaic$months, c(1, 1, 1))
  testthat::expect_identical(res_b$dtbl_mosaic$months, c(6, 6))
  testthat::expect_identical(res_m$dtbl_mosaic$first_acquired, c("2020-09-01", "2020-10-01", "2020-11-01"))
  testthat::expect_identical(res_m$nicfi_weblink, pages[[1]]$`_links`$`_self`)
  testthat::expect_identical(ncol(res_m$dtbl_mosaic), 22L)
  testthat::expect_true(inherits(res_m$dtbl_mosaic, "data.table"))
})


testthat::test_that("the 'nicfi_mosaics()' function stops when a page links to a page that was already requested", {

  pages = mock_mosaic_pages()
  pages[[2]]$`_links`$`_next` = names(pages)[1]                                    # the second page links back to the first one
  count = 0

  testthat::local_mocked_bindings(planet_api_get = function(url, planet_api_key) {
    count <<- count + 1
    if (count > 10) stop("endless loop")
    pages[[url]]
  })

  res = nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key", type = "monthly")

  testthat::expect_identical(count, 2)
  testthat::expect_identical(nrow(res$dtbl_mosaic), 3L)
})


testthat::test_that("the 'nicfi_mosaics()' function gives an error that explains the end of the free program when no mosaics are returned", {

  testthat::local_mocked_bindings(planet_api_get = function(url, planet_api_key) {
    list(`_links` = list(`_self` = "https://api.planet.com/basemaps/v1/mosaics?api_key=use_your_planet_nicfi_API_key"), mosaics = list())
  })

  msg = tryCatch(nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key"), error = function(e) conditionMessage(e))

  testthat::expect_match(msg, "no valid Planet NICFI image types", fixed = TRUE)
  testthat::expect_match(msg, "Tropical Forest Observatory", fixed = TRUE)

  testthat::expect_error(nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key", type = "yearly"), "type")
})


testthat::test_that("the 'nicfi_quads_bbox()' function returns the quads of the response and checks the Area of Interest", {

  requested = character(0)

  testthat::local_mocked_bindings(planet_api_get = function(url, planet_api_key) {
    requested <<- c(requested, url)
    mock_quads_response()
  })

  wkt_file = system.file('data_files/Sugar_Cane_Bolivia.wkt', package = "PlanetNICFI")
  WKT = readLines(wkt_file, warn = FALSE)

  res = nicfi_quads_bbox(planet_api_key = "use_your_planet_nicfi_API_key", mosaic_id = "id-2", wkt_AOI = WKT, page_size = 10)

  testthat::expect_identical(names(res), c("links", "quads", "Quad_Link"))
  testthat::expect_identical(res$quads$id_quad_page, c("639-942", "639-941"))
  testthat::expect_identical(ncol(res$quads), 12L)
  testthat::expect_true(is.na(res$links$quad_page_link_next))
  testthat::expect_match(requested, "^https://api.planet.com/basemaps/v1/mosaics/id-2/quads[?]_page_size=10&bbox=-67[.]")
  testthat::expect_identical(requested, res$Quad_Link)

  bbx = list(xmin = -67.66, xmax = -67.54, ymin = -14.35, ymax = -14.24)
  res_bbx = nicfi_quads_bbox(planet_api_key = "use_your_planet_nicfi_API_key", mosaic_id = "id-2", bbox_AOI = bbx)

  testthat::expect_identical(res_bbx$quads, res$quads)
  testthat::expect_match(res_bbx$Quad_Link, "bbox=-67.66,-14.35,-67.54,-14.24", fixed = TRUE)

  testthat::expect_error(nicfi_quads_bbox(planet_api_key = "k", mosaic_id = "id-2"), "bbox_AOI")
  testthat::expect_error(nicfi_quads_bbox(planet_api_key = "k", mosaic_id = "id-2", bbox_AOI = bbx, wkt_AOI = WKT), "ONLY one")
  testthat::expect_error(nicfi_quads_bbox(planet_api_key = "k", mosaic_id = "id-2", bbox_AOI = bbx[1:3]), "named list")        # 'ymax' is missing
  testthat::expect_error(nicfi_quads_bbox(planet_api_key = "k", mosaic_id = "id-2", bbox_AOI = c(bbx, list(zmin = 1))), "named list")
})


testthat::test_that("the 'aria2c_download_paths()' function works with the output of the two API functions and gives an error without quads", {

  pages = mock_mosaic_pages()

  testthat::local_mocked_bindings(planet_api_get = function(url, planet_api_key) {
    if (grepl("/quads", url, fixed = TRUE)) mock_quads_response() else pages[[url]]
  })

  mosaics = nicfi_mosaics(planet_api_key = "use_your_planet_nicfi_API_key", type = "monthly")
  bbx = list(xmin = -67.66, xmax = -67.54, ymin = -14.35, ymax = -14.24)
  quads = nicfi_quads_bbox(planet_api_key = "use_your_planet_nicfi_API_key", mosaic_id = "id-2", bbox_AOI = bbx)

  res_tif = aria2c_download_paths(mosaic_output = mosaics, mosaic_id = "id-2", quads_output = quads, img_type = 'tif')
  res_png = aria2c_download_paths(mosaic_output = mosaics, mosaic_id = "id-2", quads_output = quads, img_type = 'thumbnail')

  testthat::expect_identical(res_tif[c(1, 3)], quads$quads$quad_link_download)
  testthat::expect_identical(res_tif[c(2, 4)], c("        out=ID_id-2_PAGE_639-942_DATE_2020-09-01.tif", "        out=ID_id-2_PAGE_639-941_DATE_2020-09-01.tif"))
  testthat::expect_identical(res_png[c(1, 3)], quads$quads$quad_link_thumbnail)
  testthat::expect_match(res_png[c(2, 4)], "[.]png$")

  testthat::expect_error(aria2c_download_paths(mosaic_output = mosaics, mosaic_id = "id-2", quads_output = quads, img_type = 'jpg'), "img_type")
  testthat::expect_error(aria2c_download_paths(mosaic_output = mosaics, mosaic_id = "unknown", quads_output = quads), "unknown")

  quads_empty = quads
  quads_empty$quads = NULL                                                         # what 'nicfi_quads_bbox()' returns when no quad intersects with the Area of Interest

  testthat::expect_error(aria2c_download_paths(mosaic_output = mosaics, mosaic_id = "id-2", quads_output = quads_empty), "does not include any Quads")
})
