# Tests added for the drainage refinement as seen through the module (useDrainage and the
# WB_VegBasedDrainageMap input), run through a real simInit()/spades() call. The refinement
# itself is also tested directly on classifyStand() in test-drainage-and-csv.R. Shared helpers
# are in helper-simulation.R.
#
# Drainage coding (from WB_VegBasedDrainage): 1 = poorly drained, 2 = well drained.
# Class 6 is well-drained spruce and class 7 is poorly-drained spruce.

# Builds a simulation with the given drainage parameter and optional drainage map input.
makeDrainageSim <- function(name, useDrainage, withMap) {
  objects <- spruceInputs()
  if (withMap) objects$WB_VegBasedDrainageMap <- drainageMapFor()
  params <- list(WB_HartJohnstoneForestClasses = if (is.null(useDrainage)) list() else
    list(useDrainage = useDrainage))
  SpaDES.core::simInit(
    modules = moduleName, times = list(start = 0, end = 0, timeunit = "year"),
    params = params, objects = objects, paths = simPaths(name, clean = TRUE))
}

test_that("useDrainage defaults to TRUE", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- makeDrainageSim("drainage-default", useDrainage = NULL, withMap = TRUE)
    expect_true(SpaDES.core::params(sim)[[moduleName]]$useDrainage)
  })
})

test_that("useDrainage = TRUE with a supplied map splits the spruce class", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- SpaDES.core::spades(makeDrainageSim("drainage-on", TRUE, withMap = TRUE))
    result <- sim$WB_HartJohnstoneForestClassesMap
    # Spruce on poorly drained ground (1) becomes 7; on well drained ground (2) it stays 6.
    # The jack pine and poplar cells are unchanged.
    expect_equal(classValues(result), c(7, 6, 4, 1))
    expect_equal(levels(result)[[1]]$ID, 1:7)
    expect_equal(levels(result)[[1]]$class[6:7], c("wd_spruce", "pd_spruce"))
    expect_equal(nrow(coltab(result)[[1]]), 7L)
    expect_identical(names(result), "standtype")
  })
})

test_that("useDrainage = FALSE ignores a supplied drainage map", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- SpaDES.core::spades(makeDrainageSim("drainage-off", FALSE, withMap = TRUE))
    result <- sim$WB_HartJohnstoneForestClassesMap
    # Both spruce cells keep class 6 and the legend has the six standard classes.
    expect_equal(classValues(result), c(6, 6, 4, 1))
    expect_equal(levels(result)[[1]]$ID, 1:6)
  })
})

test_that("the drainage result matches calling classifyStand() directly", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- SpaDES.core::spades(makeDrainageSim("drainage-direct", TRUE, withMap = TRUE))
    inputs <- spruceInputs()
    direct <- classifyQuietly(inputs$cohortData, inputs$pixelGroupMap,
                              drainageMap = drainageMapFor())
    expect_equal(classValues(sim$WB_HartJohnstoneForestClassesMap), classValues(direct))
    expect_identical(levels(sim$WB_HartJohnstoneForestClassesMap)[[1]], levels(direct)[[1]])
  })
})

test_that("a standalone run without a drainage map generates a random one with wbutils", {
  skip_if_not_installed("SpaDES.core")
  skip_if_not_installed("wbutils")
  withSpades({
    # 20 x 20 cells of 250 m in a projected CRS, in four blocks of pixel groups holding
    # spruce, spruce, jack pine and poplar.
    template <- rast(nrows = 20, ncols = 20, xmin = 1000, xmax = 6000, ymin = 2000, ymax = 7000,
                     crs = "ESRI:102002", vals = rep(rep(1:4, each = 5), times = 20))
    objects <- spruceInputs()
    objects$pixelGroupMap <- template
    sim <- SpaDES.core::spades(SpaDES.core::simInit(
      modules = moduleName, times = list(start = 0, end = 0, timeunit = "year"),
      objects = objects, paths = simPaths("drainage-random", clean = TRUE)))

    drainage <- sim$WB_VegBasedDrainageMap
    expect_s4_class(drainage, "SpatRaster")
    expect_true(terra::compareGeom(drainage, template, stopOnError = FALSE))
    expect_true(all(as.vector(values(drainage)) %in% 1:2))

    # The refinement used the generated map: spruce is 7 on drainage 1 and 6 on drainage 2,
    # and the other classes do not depend on drainage.
    direct <- classifyQuietly(objects$cohortData, template, drainageMap = drainage)
    expect_equal(classValues(sim$WB_HartJohnstoneForestClassesMap), classValues(direct))
    pixelGroup <- as.vector(values(template))
    result <- classValues(sim$WB_HartJohnstoneForestClassesMap)
    drained <- as.vector(values(drainage))
    expect_true(all(result[pixelGroup %in% 1:2 & drained == 1] == 7))
    expect_true(all(result[pixelGroup %in% 1:2 & drained == 2] == 6))
    expect_true(all(result[pixelGroup == 3] == 4))
    expect_true(all(result[pixelGroup == 4] == 1))
  })
})

test_that("useDrainage = FALSE does not generate a drainage map", {
  skip_if_not_installed("SpaDES.core")
  skip_if_not_installed("wbutils")
  withSpades({
    sim <- SpaDES.core::spades(makeDrainageSim("drainage-none", FALSE, withMap = FALSE))
    expect_null(sim$WB_VegBasedDrainageMap)
  })
})

test_that("useDrainage = TRUE without a map, drainage module or wbutils fails clearly", {
  skip_if_not_installed("SpaDES.core")
  skip_if(requireNamespace("wbutils", quietly = TRUE),
          "wbutils is installed: the module generates a random drainage map instead")
  withSpades({
    expect_error(
      SpaDES.core::spades(makeDrainageSim("drainage-no-map", TRUE, withMap = FALSE)),
      "requires a supplied WB_VegBasedDrainageMap or the loaded WB_VegBasedDrainage module")
  })
})
