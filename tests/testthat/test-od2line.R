context("Test the od2line function")

test_that(
  desc = "od2line generates SpatialLinesDataFrame output",
  code = {
    l <- od2line(flow = flow, zones = cents_sf)
    expect_true(is(l, "sf"))
  }
)

test_that(
  desc = "od2line handles single-row flow and single-row zones inputs",
  code = {
    l_all <- od2line(flow = flow, zones = cents_sf)

    l_one <- od2line(flow = flow[2, ], zones = cents_sf)
    expect_s3_class(l_one, "sf")
    expect_equal(nrow(l_one), 1L)
    expect_equal(sf::st_geometry(l_one), sf::st_geometry(l_all[2, ]))

    l_one_dest <- od2line(flow = flow[2, ], zones = cents_sf, destinations = cents_sf)
    expect_s3_class(l_one_dest, "sf")
    expect_equal(nrow(l_one_dest), 1L)
    expect_equal(sf::st_geometry(l_one_dest), sf::st_geometry(l_all[2, ]))

    single_zone <- cents_sf[cents_sf$geo_code == flow$Area.of.residence[1], ]
    l_single_zone <- od2line(flow = flow[1, ], zones = single_zone, destinations = single_zone)
    expect_s3_class(l_single_zone, "sf")
    expect_equal(nrow(l_single_zone), 1L)
    expect_equal(sf::st_geometry(l_single_zone), sf::st_geometry(l_all[1, ]))
  }
)
