test_that("fd_cubes does not warn when rounding user-supplied lvec", {
  res_mcap <- unname(quantile(Rvcg::vcgMeshres(mcap)[[2]], 0.75))
  lvec_mcap <- seq(res_mcap * 1.01, 40.95 * res_mcap, length.out = 20)
  expect_no_message(fd_cubes(mcap, lvec = lvec_mcap))

  dem <- dem_crop(horseshoe, x0 = -469, y0 = 1267, L = 2)
  res_dem <- raster::res(dem)[1]
  lvec_dem <- seq(res_dem, 2.09, length.out = 20)
  expect_no_message(fd_cubes(dem, lvec = lvec_dem))

  df <- data.frame(t(mcap$vb)[, 1:3])
  lvec_df <- seq(0.01, 0.106, length.out = 20)
  expect_no_message(fd_cubes(df, lvec = lvec_df))
})

test_that("fd_cubes still messages when supplied min(lvec) is smaller than resolution", {
  expect_message(
    fd_cubes(mcap, lvec = c(0.001, 0.05, 0.1, 0.5)),
    "The smallest scale included in lvec is smaller than the resolution"
  )
})
