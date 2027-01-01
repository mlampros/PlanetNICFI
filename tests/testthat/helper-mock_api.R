
#.......................................................................................
# Responses as the Planet Mosaics API returns them (parsed), used in place of the API.
# The tests of this package never contact the Planet API.
#.......................................................................................

mock_mosaic = function(id, name, first, last) {

  list(`_links` = list(`_self` = paste0("https://api.planet.com/basemaps/v1/mosaics/", id, "?api_key=use_your_planet_nicfi_API_key"),
                       quads = paste0("https://api.planet.com/basemaps/v1/mosaics/", id, "/quads?api_key=use_your_planet_nicfi_API_key"),
                       tiles = paste0("https://tiles.planet.com/basemaps/v1/planet-tiles/", name, "/gmap/{z}/{x}/{y}.png?api_key=use_your_planet_nicfi_API_key")),
       bbox = list(-180, -30.145127184, 180, 30.145127184),
       coordinate_system = "EPSG:3857",
       datatype = "uint16",
       first_acquired = paste0(first, "T00:00:00.000Z"),
       grid = list(quad_size = 4096L, resolution = 4.777314267823516),
       id = id,
       interval = "1 mon",
       item_types = list("PSScene"),
       last_acquired = paste0(last, "T00:00:00.000Z"),
       level = 15L,
       name = name,
       product_type = "timelapse",
       quad_download = TRUE)
}


mock_mosaic_pages = function() {

  url_1 = "https://api.planet.com/basemaps/v1/mosaics"
  url_2 = "https://api.planet.com/basemaps/v1/mosaics?api_key=use_your_planet_nicfi_API_key&_page=2"

  pages = list()

  pages[[url_1]] = list(`_links` = list(`_next` = url_2,
                                        `_self` = "https://api.planet.com/basemaps/v1/mosaics?api_key=use_your_planet_nicfi_API_key"),
                        mosaics = list(mock_mosaic("id-1", "planet_medres_normalized_analytic_2015-12_2016-05_mosaic", "2015-12-01", "2016-06-01"),
                                       mock_mosaic("id-2", "planet_medres_normalized_analytic_2020-09_mosaic", "2020-09-01", "2020-10-01")))

  pages[[url_2]] = list(`_links` = list(`_self` = url_2),
                        mosaics = list(mock_mosaic("id-3", "planet_medres_normalized_analytic_2020-10_mosaic", "2020-10-01", "2020-11-01"),
                                       mock_mosaic("id-4", "planet_medres_normalized_analytic_2016-06_2016-11_mosaic", "2016-06-01", "2016-12-01"),
                                       mock_mosaic("id-5", "planet_medres_normalized_analytic_2020-11_mosaic", "2020-11-01", "2020-12-01")))
  pages
}


mock_quads_response = function() {

  quad = function(id, bbox) {
    list(`_links` = list(`_self` = paste0("https://api.planet.com/basemaps/v1/mosaics/id-2/quads/", id, "?api_key=use_your_planet_nicfi_API_key"),
                         download = paste0("https://api.planet.com/basemaps/v1/mosaics/id-2/quads/", id, "/full?api_key=use_your_planet_nicfi_API_key"),
                         items = paste0("https://api.planet.com/basemaps/v1/mosaics/id-2/quads/", id, "/items?api_key=use_your_planet_nicfi_API_key"),
                         thumbnail = paste0("https://tiles.planet.com/basemaps/v1/planet-tiles/x/thumb/", id, "?api_key=use_your_planet_nicfi_API_key")),
         bbox = bbox,
         id = id,
         percent_covered = 100L)
  }

  list(`_links` = list(`_self` = "https://api.planet.com/basemaps/v1/mosaics/id-2/quads?api_key=use_your_planet_nicfi_API_key"),
       items = list(quad("639-942", list(-67.67578125, -14.434680216, -67.5, -14.264383088)),
                    quad("639-941", list(-67.67578125, -14.604847155, -67.5, -14.434680216))))
}
