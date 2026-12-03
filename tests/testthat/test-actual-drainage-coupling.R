# Offline integration with the actual sibling drainage module, not a drainage
# event stand-in. Only Biomass_core is synthetic. All predictors/model are supplied.
makeActualDrainageSim <- function(name, startTime = 0, interval = 0.5,
                                  classifierParams = list(), drainageParams = list(),
                                  withBiomass = TRUE) {
  drainageDir <- file.path(dirname(moduleDir), "WB_VegBasedDrainage")
  skip_if_not(file.exists(file.path(drainageDir, "WB_VegBasedDrainage.R")),
              "Actual sibling WB_VegBasedDrainage module is unavailable")
  skip_if_not_installed("randomForest")
  paths <- simPaths(name, clean = TRUE)
  paths$modulePath <- file.path(scratch, name, "modules")
  copyModuleInto(paths$modulePath)
  target <- file.path(paths$modulePath, "WB_VegBasedDrainage")
  dir.create(file.path(target, "R"), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(file.path(drainageDir, "WB_VegBasedDrainage.R"), target),
            all(file.copy(list.files(file.path(drainageDir, "R"), full.names = TRUE),
                          file.path(target, "R"))))
  if (withBiomass) stopifnot(file.copy(
    file.path(moduleDir, "tests", "testthat", "fixtures", "Biomass_core"),
    paths$modulePath, recursive = TRUE))
  objects <- spruceInputs()
  objects$pixelGroupMap <- rast(nrows = 1, ncols = 5, xmin = 0, xmax = 500,
    ymin = 0, ymax = 100, crs = "EPSG:3005", vals = c(1:4, NA))
  labels <- c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
  train <- data.frame(standtype = factor(rep(labels, each = 4), levels = labels))
  train$drainage <- factor(ifelse(train$standtype == "spruce", "poorly.drained", "well.drained"),
                            levels = c("poorly.drained", "well.drained"))
  # One full-sample tree gives a deterministic spruce/non-spruce split; no fitting
  # downloads or plotPoints may be needed during module initialization.
  objects$WB_VegBasedDrainageModel <- randomForest::randomForest(
    drainage ~ standtype, train, ntree = 1, mtry = 1, replace = FALSE,
    sampsize = nrow(train), nodesize = 1)
  for (field in c("TWIMap", "DownslopeDistMap", "AspectMap", "WB_VBD_ClayMap",
                  "WB_VBD_SandMap", "WB_VBD_SiltMap", "WB_VBD_BDMap", "EcoProvincesMap")) {
    objects[[field]] <- init(objects$pixelGroupMap, 1)
    names(objects[[field]]) <- paste0("incoming_", field)
  }
  # A deliberately stale, supplied map must NOT disable coupling or refine the
  # base map before the actual drainage event has run.
  objects$WB_VegBasedDrainageMap <- init(objects$pixelGroupMap, 2)
  parameters <- list(
    WB_HartJohnstoneForestClasses = utils::modifyList(list(useDrainage = TRUE,
      .saveInitialTime = startTime, .plotInitialTime = startTime,
      WB_HJForestClassesTimeStep = interval, writeClassificationCsv = TRUE), classifierParams),
    WB_VegBasedDrainage = drainageParams)
  if (withBiomass) parameters$Biomass_core <- list(successionTimestep = interval,
                                                removeInitialZeroBiomass = TRUE)
  SpaDES.core::simInit(modules = c(if (withBiomass) "Biomass_core", moduleName,
    "WB_VegBasedDrainage"), params = parameters, objects = objects, paths = paths,
    times = list(start = startTime, end = startTime + 2 * interval, timeunit = "year"))
}

test_that("actual drainage runs between current base classification and final refinement", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    for (startTime in c(0, 3.25)) {
      name <- paste0("actual-drainage-", startTime)
      sim <- SpaDES.core::spades(makeActualDrainageSim(name, startTime))
      times <- startTime + (0:2) * 0.5
      done <- as.data.frame(SpaDES.core::completed(sim))
      for (i in seq_along(times)) {
        atTime <- done[done$eventTime == times[i] & done$eventType %in%
          c("reComputeHJForestClassesMap", "reComputeDrainageMap", "refineHJForestClassesMap", "plot", "save"), ]
        expect_equal(atTime$eventType, c("reComputeHJForestClassesMap", "reComputeDrainageMap",
                                        "refineHJForestClassesMap", "plot", "save"))
        expect_equal(atTime$eventPriority, c(8.5, 8.6, 8.7, 8.75, 9))
        before <- done[done$eventTime == times[i], ]
        biomass <- which(before$eventType == if (i == 1) "summaryBGM" else "update")
        expect_lt(biomass, which(before$eventType == "reComputeHJForestClassesMap"))
        file <- file.path(simPaths(name)$outputPath,
          paste0("WB_HartJohnstoneForestClasses_", formatSimulationTime(times[i]), ".tif"))
        want <- list(c(7, 7, 4, 1, NA), c(1, 1, 1, 1, NA), c(5, 5, 5, 5, NA))[[i]]
        expect_equal(classValues(rast(file)), want)
        # CSV describes cohort classification; only the raster includes drainage refinement.
        csv <- read.csv(sub("\\.tif$", ".csv", file))
        expect_equal(csv$classInt, list(c(6, 6, 4, 1), rep(1, 4), rep(5, 4))[[i]])
      }
      expect_equal(moduleEvents(sim, "refineHJForestClassesMap")$eventTime, times)
      history <- sim$WB_HartJohnstoneForestClassesAreaHistory
      expect_equal(sort(unique(history$year)), times)
      expect_true(all(history[, .N, by = .(year, classId)]$N == 1L))
      expect_true(all(history$nodata_ha > 0))
      expect_true(all(is.finite(history$area_ha) & history$area_ha >= 0))
      expect_equal(classValues(sim$WB_VegBasedDrainageMap), c(2, 2, 2, 2, NA))
      expect_equal(levels(sim$WB_HartJohnstoneForestClassesMap)[[1]]$class[6:7],
                   c("wd_spruce", "pd_spruce"))
      expect_equal(classValues(sim$WB_HartJohnstoneForestClassesMap), c(5, 5, 5, 5, NA))
    }
  })
})

test_that("actual coupled drainage follows classifier timing without Biomass", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- SpaDES.core::spades(makeActualDrainageSim("actual-drainage-no-biomass",
      startTime = 2.5, interval = 0.25, withBiomass = FALSE))
    expect_equal(moduleEvents(sim, "refineHJForestClassesMap")$eventTime, c(2.5, 2.75, 3))
    expect_equal(classValues(sim$WB_HartJohnstoneForestClassesMap), c(7, 7, 4, 1, NA))
  })
})

test_that("loaded drainage does not split classifier events when useDrainage is FALSE", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    sim <- SpaDES.core::spades(makeActualDrainageSim("actual-drainage-disabled",
      classifierParams = list(useDrainage = FALSE), withBiomass = FALSE))
    expect_equal(nrow(moduleEvents(sim, "refineHJForestClassesMap")), 0L)
    expect_equal(classValues(sim$WB_HartJohnstoneForestClassesMap), c(6, 6, 4, 1, NA))
    history <- sim$WB_HartJohnstoneForestClassesAreaHistory
    expect_true(all(history[, .N, by = .(year, classId)]$N == 1L))
    expect_true(all(history$classId <= 6))
  })
})

test_that("explicit coupled interval mismatches fail rather than reuse stale maps", {
  skip_if_not_installed("SpaDES.core")
  withSpades({
    expect_error(SpaDES.core::spades(makeActualDrainageSim("actual-drainage-mismatch",
      drainageParams = list(WB_VegBasedDrainageTimeStep = 1))), "must match")
  })
})
