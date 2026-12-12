## Each simulation year's climate is a small .vrt in the run's own outputPath that points at the
## source stacks' band. Before, every process wrote a .tif copy of every year it drew beside the
## stacks, named by its process ID, and none was removed (169 files, 1.8 GB, in one project).

climateStacks <- function(dir) {
  r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 5, ymin = 0, ymax = 5,
                   crs = "EPSG:3005", nlyrs = 3, vals = seq_len(75))
  names(r) <- paste0("year", 2001:2003)
  list(CMD = terra::writeRaster(r, file.path(dir, "CMD_historical.tif")),
       MDC = terra::writeRaster(r * 2, file.path(dir, "MDC_historical.tif")))
}

runClimateYear <- function(climDir, outDir) {
  hist <- lapply(c(CMD = "CMD_historical.tif", MDC = "MDC_historical.tif"),
                 function(f) terra::rast(file.path(climDir, f)))
  paths <- testPaths
  paths$outputPath <- outDir
  sim <- SpaDES.core::simInit(times = list(start = 2001, end = 2003), modules = moduleName,
                              paths = paths, objects = list(historicalClimateRasters = hist,
                                                             projectedClimateRasters = hist))
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  list(pid = Sys.getpid(), source = terra::sources(sim$currentClimateRasters),
       names = names(sim$currentClimateRasters), values = terra::values(sim$currentClimateRasters))
}

test_that("parallel processes write nothing beside the climate stacks; each run reads its own .vrt", {
  skip_on_os("windows")                          # forks two R processes
  climDir <- withr::local_tempdir()
  climateStacks(climDir)
  before <- list.files(climDir)

  runs <- parallel::mclapply(1:2, function(i) {
    runClimateYear(climDir, file.path(testPaths$outputPath, i))
  }, mc.cores = 2)
  expect_false(identical(runs[[1]]$pid, runs[[2]]$pid))

  expect_identical(list.files(climDir), before)  # no copies of any year beside the stacks
  for (i in 1:2) {
    expect_match(runs[[i]]$source, "climate_simYear2003_climYear2003\\.vrt$")
    expect_true(startsWith(normalizePath(runs[[i]]$source), normalizePath(file.path(testPaths$outputPath, i))))
  }

  ## the .vrt gives that year's layer of each variable
  expect_identical(runs[[1]]$names, c("CMD", "MDC"))
  expect_equal(runs[[1]]$values[, "CMD"], 51:75)
  expect_equal(runs[[1]]$values[, "MDC"], 2 * (51:75))
})
