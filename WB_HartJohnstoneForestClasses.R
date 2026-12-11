defineModule(sim, list(
  name = "WB_HartJohnstoneForestClasses",
  description = paste("The aim of this module is to classify cohortData into predefined vegetation classes to be reclassified as lichen by another module"),
  keywords = c("lichen", "habitat types"),
  authors =  c(
    person("Pierre", "Racine", email= "pierre.racine@sbf.ulaval.ca", role = "cre")
  ),
  childModules = character(0),
  version = list(WB_HartJohnstoneForestClasses = "0.0.0.1000"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  # citation = list("citation.bib"),
  # documentation = deparse(list("README.txt", "WB_HartJohnstoneForestClasses.Rmd")),
  reqdPkgs = list("SpaDES.tools", "data.table", "reproducible", "LandR", "terra", "ggplot2"),
  loadOrder = list(after = c("Biomass_core")),
  parameters = rbind(
    defineParameter(".plots", "character", "screen", NA, NA,
                    "Used by Plots function, which can be optionally used here"),
    defineParameter(".plotInitialTime", "numeric", NA_real_, NA, NA,
                    "Describes the simulation time at which the first plot event should occur."),
    defineParameter(".plotInterval", "numeric", NA_real_, NA, NA,
                    "Describes the simulation time interval between plot events."),
    defineParameter("plotAndSaveFinalSummary", "logical", TRUE, NA, NA,
                    "Record class areas at each classification, then display and save a PNG summary in the output folder at simulation end, independently of recurring map plots and TIFF saving."),
    defineParameter("WB_HJForestClassesTimeStep", "numeric", NA_real_, NA, NA,
                     "NA follows the core succession interval (10 years standalone); an explicit value must match the core when coupled."),
    defineParameter(".saveInitialTime", "numeric", NA_real_, NA, NA,
                    "Describes the simulation time at which the first save event should occur."),
    defineParameter(".saveInterval", "numeric", NA_real_, NA, NA,
                    "This describes the simulation time interval between save events."),
    defineParameter(".useCache", "logical", FALSE, NA, NA,
                    paste("Should caching of events or module be activated?",
                          "This is generally intended for data-type modules, where stochasticity",
                          "and time are not relevant")),
    defineParameter("jackPineSp", "character", c("Pinu_ban"), NA, NA,
                    "List of jackpine species. Can also be the whole genus: \"Pinu\""),
    defineParameter("larchSp", "character", c("Lari"), NA, NA,
                    "List of larch species. Can also be the whole genus: \"Lari\""),
    defineParameter("spruceSp", "character", c("Pice"), NA, NA,
                    "List of larch species. Can also be the whole genus: \"Pice\""),
    defineParameter("otherConiferSp", "character",
                    c("Abie", "Calc", "Cham", "Juni", "Pinu", "Pseu", "Sequ", "Taxu", "Thuj", "Tsug"), NA, NA,
                    "Case-insensitive literal species-code prefixes for additional conifers. Assigned only after jack pine, larch and spruce; character(0) disables this group."),
    defineParameter("writeClassificationCsv", "logical", FALSE, NA, NA,
                    paste("Whether to write a classification summary CSV file",
                          "(WB_HartJohnstoneForestClasses_<time>.csv) in the output path at each classification.")),
    defineParameter("useDrainage", "logical", TRUE, NA, NA,
                    paste("Whether to use the WB_VegBasedDrainage module map to refine ",
                          "spruce classes into poorly-drained spruce (pd_spruce) and ",
                          "well-drained sprice (wd_spruce)"))
  ),
  inputObjects = bindrows(
    expectsInput("cohortData",  "data.table",
                 desc = paste("Initial community table, created from available biomass (g/m2)",
                              "age and species cover data, as well as ecozonation information",
                              "Columns: B, pixelGroup, speciesCode")),
    expectsInput("pixelGroupMap", "SpatRaster",
                 desc = "Initial community map that has mapcodes match initial community table"),
    expectsInput("WB_VegBasedDrainageMap", "SpatRaster",
                 desc = "WB_VegBasedDrainage drainage map raster (1 = poorly drained, 2 = well drained)")
    ),

  outputObjects = bindrows(
    createsOutput("WB_HartJohnstoneForestClassesAreaHistory", "data.table",
                  desc = "Class areas in hectares at each classification time, including zero-area classes and NoData area; available when plotAndSaveFinalSummary is TRUE."),
    createsOutput("WB_HartJohnstoneForestClassesMap", "RasterLayer",
                  desc = paste("Raster map classified into pre-defined",
                               "vegetation classes"))
  )
))

# Events
# SpaDES calls this function for each event of the module. The event type selects the branch:
# init (once, at simulation start), reComputeHJForestClassesMap (the classification, repeated
# every classification interval), refineHJForestClassesMap (coupled drainage only),
# plot and save (optional, only scheduled when their initial
# times are set), and plotAndSaveFinalSummary (once at the end, enabled by its parameter).
# Event priorities decide the order of events scheduled at the same time:
# lower numbers run first: classification (8.5), coupled drainage (8.6), spruce
# refinement (8.7), plot (8.75), save (9). Outputs always see the finalized map.
doEvent.WB_HartJohnstoneForestClasses = function(sim, eventTime, eventType) {
  # browser()
  switch(
    eventType,
    
    init = {
      # Prepare inputs (supplied or generated) for the first classification event.
      mod$coupledDrainage <- usesCoupledForestDrainage(sim)
      sim <- Init(sim)
      # The classification interval follows Biomass_core's succession time step so the map is
      # recomputed exactly when the cohorts change. When Biomass_core is absent (standalone
      # runs) it falls back to 10 years. NA means "follow the core module".
      interval <- P(sim)$WB_HJForestClassesTimeStep
      coreInterval <- params(sim)$Biomass_core$successionTimestep
      # Only NA asks for the default; NaN and vectors must fail before scheduling events.
      if (length(interval) != 1L || !(is.numeric(interval) || identical(interval, NA)))
        stop("Classification interval must be a single finite positive number (or NA).")
      if (is.na(interval) && !is.nan(interval)) interval <- if (is.null(coreInterval)) 10 else coreInterval
      # Reject unusable intervals, and explicit values that would disagree with the core module.
      if (length(interval) != 1L || !is.numeric(interval) || !is.finite(interval) || interval <= 0)
        stop("Classification interval must be finite and positive.")
      if (!is.null(coreInterval) && !isTRUE(all.equal(interval, as.numeric(coreInterval))))
        stop("WB_HJForestClassesTimeStep must match Biomass_core successionTimestep.")
      # Keep the interval and the number of classifications done in the module environment.
      # Next times are computed from the start time and this counter, not from
      # time(sim) + interval, so they never drift from the succession schedule.
      mod$classificationInterval <- interval
      mod$classificationIndex <- 0L
      # First classification at the simulation start time.
      sim <- scheduleEvent(sim, time(sim), "WB_HartJohnstoneForestClasses", "reComputeHJForestClassesMap", 8.5)
      # Plot and save are opt-in: they are only scheduled when an initial time is given (not NA).
      if (!is.na(P(sim)$.plotInitialTime))
        sim <- scheduleEvent(sim, P(sim)$.plotInitialTime, "WB_HartJohnstoneForestClasses", "plot", 8.75)
      if (!is.na(P(sim)$.saveInitialTime))
        sim <- scheduleEvent(sim, P(sim)$.saveInitialTime, "WB_HartJohnstoneForestClasses", "save", 9)
      # The final summary runs after classification, map plotting and saving at the end time.
      if (isTRUE(P(sim)$plotAndSaveFinalSummary)) {
        sim$WB_HartJohnstoneForestClassesAreaHistory <- data.table::data.table()
        sim <- scheduleEvent(sim, end(sim), "WB_HartJohnstoneForestClasses", "plotAndSaveFinalSummary", 10)
      }
    },

    reComputeHJForestClassesMap = {
      # Classify the stands from the current cohort data and replace the map in sim.
      sim <- reComputeHJForestClassesMap(sim, useDrainage = !mod$coupledDrainage)
      if (mod$coupledDrainage) {
        # Drainage owns its 8.6 event and reads this time's six-class map. Do not
        # consult an old drainage raster or classify cohorts again during refinement.
        sim <- scheduleEvent(sim, time(sim), "WB_HartJohnstoneForestClasses", "refineHJForestClassesMap", 8.7)
      } else {
        sim <- recordHJForestClassAreas(sim)
      }
      # Count this classification and schedule the next one, unless it would fall after the
      # end of the simulation.
      mod$classificationIndex <- mod$classificationIndex + 1L
      nextTime <- start(sim) + mod$classificationIndex * mod$classificationInterval
      if (nextTime <= end(sim))
        sim <- scheduleEvent(sim, nextTime, "WB_HartJohnstoneForestClasses", "reComputeHJForestClassesMap", 8.5)
    },

    refineHJForestClassesMap = {
      drainage <- sim$WB_VegBasedDrainageMap
      if (!inherits(drainage, "SpatRaster") || terra::nlyr(drainage) != 1L)
        stop("Coupled spruce refinement requires WB_VegBasedDrainageMap from the current drainage event.")
      if (!terra::compareGeom(sim$WB_HartJohnstoneForestClassesMap, drainage, stopOnError = FALSE))
        stop("Coupled spruce refinement requires matching forest and drainage map geometry.")
      sim$WB_HartJohnstoneForestClassesMap <- refineSpruceClasses(
        sim$WB_HartJohnstoneForestClassesMap, drainage)
      # Exactly one finalized snapshot per classification time, after drainage.
      sim <- recordHJForestClassAreas(sim)
    },

    plot = {
      # Draw the current map. Plot() is from SpaDES.core and uses the active plotting device.
      Plot(sim$WB_HartJohnstoneForestClassesMap)
      # Plot at .plotInterval, or at the classification interval when it is NA.
      interval <- if (is.na(P(sim)$.plotInterval)) mod$classificationInterval else P(sim)$.plotInterval
      if (!is.finite(interval) || interval <= 0) stop("Plot interval must be finite and positive.")
      sim <- scheduleEvent(sim, time(sim) + interval, "WB_HartJohnstoneForestClasses", "plot", 8.75)
    },

    plotAndSaveFinalSummary = {
      # Use the same graph for the active graphics device and the output PNG.
      summaryPlot <- plotForestClassAreas(sim$WB_HartJohnstoneForestClassesAreaHistory)
      print(summaryPlot)
      # The end-time stamp distinguishes simulation lengths; an existing PNG is overwritten.
      fname <- file.path(outputPath(sim), paste0("WB_HartJohnstoneForestClasses_finalSummary_",
                                                formatSimulationTime(time(sim)), ".png"))
      ggplot2::ggsave(fname, plot = summaryPlot, width = 11, height = 6, units = "in", dpi = 300)
    },

    save = {
      # Save the current map as a GeoTIFF named with the zero-padded simulation time
      # (for example WB_HartJohnstoneForestClasses_050.tif, or _002.5.tif for a fractional
      # time) in the simulation output folder.
      # INT1U (unsigned 8 bit) is enough because class codes are 1 to 7. A file with the
      # same name is overwritten.
      fname <- file.path(outputPath(sim), paste0("WB_HartJohnstoneForestClasses_", formatSimulationTime(time(sim)), ".tif"))
      terra::writeRaster(sim$WB_HartJohnstoneForestClassesMap, fname, datatype = "INT1U", overwrite = TRUE)

      # Reschedule at .saveInterval, or at the classification interval when it is NA.
      interval <- if (is.na(P(sim)$.saveInterval)) mod$classificationInterval else P(sim)$.saveInterval
      if (!is.finite(interval) || interval <= 0) stop("Save interval must be finite and positive.")
      sim <- scheduleEvent(sim, time(sim) + interval, "WB_HartJohnstoneForestClasses", "save", 9)
    },
    # Any other event type is a programming error: warn instead of silently ignoring it.
    warning(paste("Undefined event type: \'", current(sim)[1, "eventType", with = FALSE],
              "\' in module \'", current(sim)[1, "moduleName", with = FALSE], "\'", sep = ""))
  )
  # SpaDES expects the modified simulation object back.
  return(invisible(sim))
}

Init <- function(sim) {
  # We initiate a fake cohortData here because it is dependent on sim$pixelGroupMap
  # We do that only if it is not supplied by another module (like Biomass_core)
  # We have also set loadOrder to "after Biomass_core" so pixelGroupMap should be initialized
  if (!suppliedElsewhere(sim$cohortData) && !is.null(sim$pixelGroupMap)) {
    nbGroup <- length(unique(values(sim$pixelGroupMap)))
    message("##############################################################################")   
    message("cohortData not supplied.")   
    message("Please provide one. Generating random cohort data for ", nbGroup, " pixel groups...")
    sim$cohortData <- getRandomCohortData(nbPixelGroup = nbGroup, 
                                          pixelSize = res(sim$pixelGroupMap)[1])
  }
  
  if (P(sim)$useDrainage){
    message("##############################################################################")   
    message("useDrainage set to TRUE. Using WB_VegBasedDrainageMap to refine the spruce classes into well drained and poorly drained spruce...")
    if (!usesCoupledForestDrainage(sim) && is.null(sim$WB_VegBasedDrainageMap)) {
      # Standalone only: when the drainage module is loaded, a missing map is an error
      # (handled in refineHJForestClassesMap), never a reason to fabricate one.
      if (!requireNamespace("wbutils", quietly = TRUE))
        stop("useDrainage = TRUE requires a supplied WB_VegBasedDrainageMap or the loaded WB_VegBasedDrainage module; otherwise set useDrainage = FALSE. (A random test map can be generated if the 'wbutils' package is installed.)")
      message("WB_VegBasedDrainageMap not supplied and no drainage module loaded.")
      message("Please provide one. Generating a random drainage map (1 = poorly drained, 2 = well drained)...")
      sim$WB_VegBasedDrainageMap <- getRandomDrainageMap(sim$pixelGroupMap)
    }
  }
  else {
    message("useDrainage set to FALSE. Not using any drainage map to refine WB_HartJohnstoneForestClasses...")
  }
  return(invisible(sim))
}

# Random two-class drainage map (1 = poorly drained, 2 = well drained) on the grid of `template`.
# Test data for standalone runs only. Needs the wbutils package.
getRandomDrainageMap <- function(template) {
  drainage <- wbutils::getRandomCategoricalMap(
    origin = c(terra::xmin(template), terra::ymin(template)),
    ncol = terra::ncol(template),
    nrow = terra::nrow(template),
    pixelsize = terra::res(template)[1],
    crs = terra::crs(template),
    nbregion = 20,
    valuevect = 1:2
  )
  # The helper rounds the pixel size up: force the exact grid of the template.
  terra::ext(drainage) <- terra::ext(template)
  names(drainage) <- "drainage"
  drainage
}

usesCoupledForestDrainage <- function(sim) {
  loaded <- SpaDES.core::modules(sim)
  # A supplied map may be stale, so coupling depends on the loaded module, not the map.
  loadedNames <- c(names(loaded), unlist(loaded, use.names = FALSE))
  isTRUE(P(sim)$useDrainage) && "WB_VegBasedDrainage" %in% loadedNames
}

recordHJForestClassAreas <- function(sim) {
  if (isTRUE(P(sim)$plotAndSaveFinalSummary)) {
    sim$WB_HartJohnstoneForestClassesAreaHistory <- data.table::rbindlist(list(
      sim$WB_HartJohnstoneForestClassesAreaHistory,
      forestClassAreas(sim$WB_HartJohnstoneForestClassesMap, time(sim))))
  }
  invisible(sim)
}

reComputeHJForestClassesMap <- function(sim, useDrainage = TRUE) {
  drainageMap <- NULL
  if (useDrainage && P(sim)$useDrainage && !is.null(sim$WB_VegBasedDrainageMap)){
    drainageMap <- sim$WB_VegBasedDrainageMap
  }
  
  sim$WB_HartJohnstoneForestClassesMap <- classifyStand(
    cohortData = sim$cohortData, 
    pixelGroupMap = sim$pixelGroupMap,
    jackPineSp = P(sim)$jackPineSp,
    larchSp = P(sim)$larchSp,
    spruceSp = P(sim)$spruceSp,
    otherConiferSp = P(sim)$otherConiferSp,
    drainageMap = drainageMap,
    classificationTablePath = if (isTRUE(P(sim)$writeClassificationCsv))
      file.path(getPaths()$outputPath, paste0("WB_HartJohnstoneForestClasses_", formatSimulationTime(time(sim)), ".csv"))
  )
  return(invisible(sim))
}

.inputObjects <- function(sim) {
  userTags <- c(currentModule(sim), "function:.inputObjects") 
  
  if(!suppliedElsewhere("pixelGroupMap", sim)){
    nbGroup <- 200
    pixelGroupRastWidth <- 1000
    message("##############################################################################")
    message("pixelGrouMap not supplied.")
    message("Please provide one. Creating random map ", pixelGroupRastWidth, " pixels by ",
            pixelGroupRastWidth, " pixels with ", nbGroup, " groups...")

    sim$pixelGroupMap <- Cache(
      getRandomCategoricalMap,
      origin = c(-667296, 1758502),
      ncol = pixelGroupRastWidth,
      nrow = pixelGroupRastWidth,
      crs = "ESRI:102002",
      nbregion = nbGroup,
      seed = 100,
      userTags = c(userTags, "WB_pixelGroupMap"),
      omitArgs = c("userTags")
    )
  }

  return(invisible(sim))
}


