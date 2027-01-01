
#.......................................................................................
# tests of the functions that download or process files (without the Planet API)
#.......................................................................................


local_file_url = function(path) {
  paste0(ifelse(.Platform$OS.type == "windows", "file:///", "file://"), normalizePath(path, winslash = "/"))
}


testthat::test_that("the 'sequential_download_paths()' function saves the files unchanged (binary mode) and checks its input", {

  dir_in = tempfile("nicfi_in_")
  dir_out = tempfile("nicfi out ")                                                 # a directory name that includes spaces
  dir.create(dir_in)
  dir.create(dir_out)
  on.exit(unlink(c(dir_in, dir_out), recursive = TRUE), add = TRUE)

  bytes = as.raw(c(0:255, 13, 10, 26, 0, 10, 13, 255))                             # includes line endings and the end-of-file byte of text mode
  src = file.path(dir_in, c("first.bin", "second.bin"))
  writeBin(bytes, src[1])
  writeBin(rev(bytes), src[2])

  paths = c(local_file_url(src[1]), "        out=ID_a_PAGE_1_DATE_2020-09-01.tif",
            local_file_url(src[2]), "        out=ID_a_PAGE_2_DATE_2020-09-01.tif")

  res = sequential_download_paths(aria2c_file_paths = paths, default_directory = dir_out, download_method = "auto", verbosity = 0)

  out = file.path(dir_out, c("ID_a_PAGE_1_DATE_2020-09-01.tif", "ID_a_PAGE_2_DATE_2020-09-01.tif"))

  testthat::expect_true(all(file.exists(out)))
  testthat::expect_identical(readBin(out[1], what = "raw", n = 1000), bytes)
  testthat::expect_identical(readBin(out[2], what = "raw", n = 1000), rev(bytes))

  testthat::expect_error(sequential_download_paths(aria2c_file_paths = paths[1:3], default_directory = dir_out), "aria2c_download_paths")
  testthat::expect_error(sequential_download_paths(aria2c_file_paths = character(0), default_directory = dir_out), "aria2c_download_paths")
  testthat::expect_error(sequential_download_paths(aria2c_file_paths = paths, default_directory = dir_out, verbosity = 3), "verbosity")
})


testthat::test_that("the 'create_VRT_from_dir()' function uses only the files that end with the file extension", {

  dir_tifs = tempfile("nicfi_vrt_")
  dir.create(dir_tifs)
  on.exit(unlink(dir_tifs, recursive = TRUE), add = TRUE)

  for (i in 1:2) {
    rst = terra::rast(nrows = 4, ncols = 4, xmin = (i - 1) * 4, xmax = i * 4, ymin = 0, ymax = 4, crs = "EPSG:3857")
    terra::values(rst) = (1:16) * i
    terra::writeRaster(rst, file.path(dir_tifs, c("first.tif", "second.TIF")[i]), overwrite = TRUE)
  }

  writeLines("not an image", file.path(dir_tifs, "first.tif.aux.xml"))            # includes '.tif' but does not end with it
  writeLines("not an image", file.path(dir_tifs, "notes_about_tifs.txt"))

  vrt = file.path(dir_tifs, "mosaic.vrt")
  res = create_VRT_from_dir(dir_tifs = dir_tifs, output_path_VRT = vrt, file_extension = '.tif', verbose = FALSE)

  testthat::expect_true(file.exists(vrt))

  vrt_lines = readLines(vrt, warn = FALSE)
  sources = grep("<SourceFilename", vrt_lines, value = TRUE)

  testthat::expect_identical(length(sources), 2L)
  testthat::expect_true(any(grepl("first.tif<", sources, fixed = TRUE)) & any(grepl("second.TIF<", sources, fixed = TRUE)))
  testthat::expect_false(any(grepl("aux.xml", vrt_lines, fixed = TRUE)))

  rst_vrt = terra::rast(vrt)
  testthat::expect_identical(dim(rst_vrt)[1:2], c(4, 8))                           # the two images side by side

  testthat::expect_match(proj_info_extract(path_to_raster = vrt), "^[+]proj")

  dir_empty = tempfile("nicfi_empty_")
  dir.create(dir_empty)
  on.exit(unlink(dir_empty, recursive = TRUE), add = TRUE)
  writeLines("not an image", file.path(dir_empty, "first.tif.aux.xml"))

  testthat::expect_error(create_VRT_from_dir(dir_tifs = dir_empty, output_path_VRT = file.path(dir_empty, "mosaic.vrt")), "does not include any files")
})


testthat::test_that("the 'nicfi_crop_images()' function crops an image to the bounding box", {

  dir_crop = tempfile("nicfi_crop_")
  dir.create(dir_crop)
  on.exit(unlink(dir_crop, recursive = TRUE), add = TRUE)

  rst = terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 8, ymin = 0, ymax = 8, crs = "EPSG:3857")
  terra::values(rst) = 1:64
  pth_in = file.path(dir_crop, "image.tif")
  pth_out = file.path(dir_crop, "image_cropped.tif")
  terra::writeRaster(rst, pth_in)

  res = nicfi_crop_images(input_pth = pth_in, output_pth = pth_out, bbox_AOI = list(xmin = 2, xmax = 6, ymin = 1, ymax = 4), resize_method = 'near')

  testthat::expect_true(isTRUE(res) & file.exists(pth_out))

  rst_out = terra::rast(pth_out)

  testthat::expect_identical(dim(rst_out)[1:2], c(3, 4))
  testthat::expect_equal(as.vector(terra::ext(rst_out)), c(xmin = 2, xmax = 6, ymin = 1, ymax = 4))
  testthat::expect_equal(as.vector(terra::values(rst_out)), as.vector(terra::values(terra::crop(rst, terra::ext(2, 6, 1, 4)))))
})


testthat::test_that("the 'aria2c_bulk_donwload()' function gives an error when 'aria2c' is not installed", {

  testthat::skip_on_os("windows")

  dir_empty = tempfile("nicfi_path_")
  dir.create(dir_empty)
  old_path = Sys.getenv("PATH")
  on.exit({ Sys.setenv(PATH = old_path); unlink(dir_empty, recursive = TRUE) }, add = TRUE)

  Sys.setenv(PATH = dir_empty)                                                     # a search path without 'aria2c'
  msg = tryCatch(aria2c_bulk_donwload(vector_or_file_path = c("https://example.com/a.tif", "        out=a.tif"), default_directory = dir_empty),
                 error = function(e) conditionMessage(e))
  Sys.setenv(PATH = old_path)

  testthat::expect_match(msg, "'aria2c' command was not found", fixed = TRUE)
})
