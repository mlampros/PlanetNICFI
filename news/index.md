# Changelog

## PlanetNICFI 1.0.6

- **This is the last version of the package.** The free access to the
  PlanetScope Tropical Mosaics through the NICFI Satellite Data Program
  ended at the start of March 2025 (see
  <https://github.com/mlampros/PlanetNICFI/issues/2>). Since then the
  Planet Mosaics API returns these mosaics only to accounts with a paid
  ‘Tropical Forest Observatory’ subscription. I no longer have access to
  the imagery and I can not test the package against the API, therefore
  the package is being archived on CRAN (January 2027) and it is no
  longer maintained. The changes of this version were tested with saved
  responses and with a local web server, not with the Planet Mosaics
  API.
- The *nicfi_mosaics()* and *nicfi_quads_bbox()* functions now give an
  error that explains the end of the free program when the Planet API
  does not accept the API key (HTTP status 401 or 403) or returns no
  mosaics. Any other failed request gives an error with the HTTP status.
  The API key that is part of a weblink is not shown in these error
  messages.
- The *nicfi_mosaics()* function now returns the mosaics of all pages of
  the response (it follows the link to the next page). Before, only the
  mosaics of the first page were returned.
- The *aria2c_bulk_donwload()* function now also works if the
  *default_directory* includes spaces (before, the files were saved in
  another directory without an error), it gives an error if the ‘aria2c’
  command is not installed, and the message for a failed download points
  to the exit status values of ‘aria2c’.
- The *sequential_download_paths()* function now downloads the files in
  binary mode (before, the images could be corrupted on Windows with
  some download methods), it gives an error if a download fails and it
  checks the *aria2c_file_paths* parameter.
- The *create_VRT_from_dir()* function now uses only the files that end
  with the *file_extension* (before, a file such as ‘image.tif.aux.xml’
  was used too) and it gives an error if the .vrt file was not created.
- The *aria2c_download_paths()* function gives an error if the output of
  the *nicfi_quads_bbox()* function does not include any Quads, and the
  *nicfi_quads_bbox()* function gives an error if one of ‘xmin’, ‘xmax’,
  ‘ymin’, ‘ymax’ is missing in the *bbox_AOI* parameter.
- I replaced the Planet API key that was part of the weblinks in the two
  test data files (*tests/testthat/mosaics.RDS* and
  *tests/testthat/quads.RDS*) with a placeholder.
- I added tests for the exported functions. The tests do not contact the
  Planet API.
- I replaced the ‘tic’ Github action with the ‘R-CMD-check’ and
  ‘pkgdown’ Github actions and I updated the remaining Github actions
  and the README.md file.

## PlanetNICFI 1.0.5

CRAN release: 2023-09-28

- I updated the README.md file by including the weblink for the “NICFI
  Satellite Data Program user community code repositories”
- I moved the ‘RStoolbox’ package from Suggests in the DESCRIPTION file
  because it was archived on CRAN
- I removed the ‘raster’ and ‘sp’ R packages from the Suggests in the
  DESCRIPTION file
- I commented out an error case in the ‘nicfi_mosaics()’ R function
  because it seems that since 2023-09-01 the previously supported .tif
  type “PSScene4Band” no longer exists
- I added a message to the ‘aria2c_bulk_donwload()’ function in case
  that the ‘system2()’ function internally does not return the value ‘0’
  (a value of ‘0’ corresponds to a successful download)

## PlanetNICFI 1.0.4

CRAN release: 2022-02-06

- I’ve added the “figures” folder in the “man” directory
- I updated the *README.md* file

## PlanetNICFI 1.0.4

CRAN release: 2022-02-06

- I’ve included the *sequential_download_paths()* for a sequential
  download of the imagery that doesn’t require the *aria2c* system
  requirement (it utilizes internally the base *download.file()*
  function)
- I removed the *‘suppress_warnings’* parameter from the
  *‘proj_info_extract()’* function
- The package *‘raster’* was moved to suggests. I can not replace it
  with the *‘terra’* package because the latter is not yet supported
  from the *‘RStoolbox’* package (see vignette)
- I removed the *‘gdalUtils’* package due to the fact that it currently
  gives an error in the *‘r-devel-windows-x86_64-new-UL’* test Flavor on
  CRAN
- I removed the *‘return_raster’* parameter from the
  *‘nicfi_crop_images()’* function because I replaced the
  *‘gdalUtils::gdalwarp()’* function with the *‘sf::gdal_utils()’*
  function
- I’ve updated the README.md file

## PlanetNICFI 1.0.3

CRAN release: 2021-07-22

- I’ve added an error case if the user does not have a valid
  registration for the NICFI Image data (see issue
  <https://github.com/mlampros/PlanetNICFI/issues/1>)

## PlanetNICFI 1.0.2

- I updated the *README.md* file

## PlanetNICFI 1.0.1

CRAN release: 2021-06-14

- I’ve included the *URL* in the *DESCRIPTION* file
- I’ve included the *proj_info_extract()* function and modified the
  examples of the package documentation
- I’ve modified the *README.md* file by including additional information
  (especially about instructions on how to use the *docker* image)
- I’ve included the *virt_rast.vrt* file in the *data_files* directory
  and I also added one test case

## PlanetNICFI 1.0.0

CRAN release: 2021-06-10
