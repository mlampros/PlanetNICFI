# Returns all 'monthly' or 'bi-annually' mosaic files of the NICFI data

Returns all 'monthly' or 'bi-annually' mosaic files of the NICFI data

## Usage

``` r
nicfi_mosaics(
  planet_api_key,
  type = "monthly",
  crs_bbox = 4326,
  URL = "https://api.planet.com/basemaps/v1/mosaics",
  verbose = FALSE
)
```

## Arguments

- planet_api_key:

  a character string specifying the Planet API key (see the references
  on how to acquire this key)

- type:

  a character string specifying the type of NICFI data. It can be either
  'monthly' or 'bi_annually'

- crs_bbox:

  an integer specifying the Coordinates Reference System for the
  bounding box computation only.

- URL:

  this character string specifies the default URL which is required to
  come to the output mosaic metadata information

- verbose:

  a boolean. If TRUE then information will be printed out in the console

## Value

an object of class list

## Details

The free access to the PlanetScope Tropical Mosaics through the NICFI
Satellite Data Program ended at the start of March 2025. Since then the
Planet Mosaics API returns these mosaics only to accounts with a paid
'Tropical Forest Observatory' subscription (see
<https://github.com/mlampros/PlanetNICFI/issues/2>). An API key without
access gives an error.

The Planet Mosaics API returns the mosaics in pages. The function
follows the link to the next page until all mosaics are received.

## References

https://developers.planet.com/quickstart/

https://developers.planet.com/quickstart/apis/

https://developers.planet.com/docs/basemaps/reference/#tag/Basemaps-and-Mosaics

## Examples

``` r

if (FALSE) { # \dontrun{

require(PlanetNICFI)

api_key = 'use_your_planet_nicfi_API_key'

#........
# monthly
#........

mosaic_files = nicfi_mosaics(planet_api_key = api_key,
                             type = 'monthly',
                             crs_bbox = 4326,
                             URL = 'https://api.planet.com/basemaps/v1/mosaics',
                             verbose = TRUE)
#............
# bi-annually
#............

mosaic_files = nicfi_mosaics(planet_api_key = api_key,
                             type = 'bi_annually',
                             crs_bbox = 4326,
                             URL = 'https://api.planet.com/basemaps/v1/mosaics',
                             verbose = TRUE)

#........................................
# WKT of the area covered from NICFI data
#........................................

nicfi_aoi = sf::st_as_sfc(mosaic_files$dtbl_mosaic$mosaic_wkt[1], crs = 4326)
cat(sf::st_as_text(nicfi_aoi))

} # }
```
