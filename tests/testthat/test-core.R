library(RSAGA)

# The following tests are not meant for CRAN.
# SAGA will normally be located automatically by RSAGA through
# a rsaga.env() call; however, I am hard-coding the paths of
# multiple SAGA versions in order to run multiple compatibility
# tests. Use NULL to let RSAGA try to find a SAGA installation.
# SAGA_PATH <- NULL
SAGA_PATH <- "C:/Progra~1/SAGA"
# SAGA_PATH <- "C:/Progra~1/saga-9.7.2_x64"
# SAGA_PATH <- "C:/Progra~1/saga-9.7.0_x64"
# SAGA_PATH <- "C:/Progra~1/saga-9.6.0_x64"
# SAGA_PATH <- "C:/Progra~1/saga-9.5.0_x64"
# SAGA_PATH <- "C:/Progra~1/saga-9.3.3_x64"
# SAGA_PATH <- "C:/Progra~1/saga-9.0.0_x64"
# SAGA_PATH <- "C:/Progra~1/saga-8.5.0_x64"
# SAGA_PATH <- "C:/Progra~1/saga_8.1.3_x64"
# SAGA_PATH <- "C:/Progra~1/saga_2.3.1_x64"

# env <- rsaga.env(path = SAGA_PATH)

test_that("Link to saga", {
  testthat::skip_on_cran()

  env <- rsaga.env(path = SAGA_PATH)

  expect_equal(typeof(env$version), "character")
})


required_modules <- list(
  io_gdal = c("Import Raster"),
  io_grid = c("Import ESRI Arc/Info Grid", "Export ESRI Arc/Info Grid"),
  ta_morphometry = c("Slope, Aspect, Curvature"),
  ta_preprocessor = c("Fill Sinks (Wang & Liu)", "Fill Sinks XXL (Wang & Liu)", "Sink Drainage Route Detection", "Sink Removal"),
  grid_tools = c("Close Gaps", "Close One Cell Gaps"),
  ta_lighting = c("Analytical Hillshading"),
  ta_lighting = c("Potential Incoming Solar Radiation"),
  grid_filter = c("Simple Filter", "Gaussian Filter"),
  ta_hydrology = c("Flow Accumulation (Top-Down)", "SAGA Wetness Index"),
  grid_calculus = c("Grid Calculator"),
  shapes_grid = c("Contour Lines from Grid", "Add Grid Values to Points",
                  # "Grid Values to Points",
                  "Grid Cells to Points/Polygons",
                  "Grid Values to Points (randomly)"),
  grid_gridding = c("Inverse Distance Weighted", "Nearest Neighbour",
                    # "Modifed Quadratic Shepard",
                    "Modified Quadratic Shepard",
                    "Triangulation"),
  shapes_polygons = c("Intersect", "Union")
)


test_that("All required SAGA libraries could be found", {
  testthat::skip_on_travis()
  testthat::skip_on_cran()

  env <- rsaga.env(path = SAGA_PATH)

  expect_true(all(names(required_modules) %in% rsaga.get.libraries(path = env$modules))
)
})

test_that("All required SAGA modules could be found", {
  testthat::skip_on_travis()
  testthat::skip_on_cran()

  env <- rsaga.env(path = SAGA_PATH)

  CHK <- TRUE
  for (i in 1:length(required_modules)) {
    lib <- names(required_modules)[i]
    chk <- required_modules[[i]] %in% rsaga.get.lib.modules(lib = lib, env = env)$name
    if (!all(chk))
      cat("The following module(s) is/are missing from library '", lib, "':\n",
          paste0("- ", required_modules[[i]][!chk], collapse = "\n"),
          "\n", sep = "")
    CHK <- CHK & all(chk)
  }

  expect_true(CHK)
})

test_that("Error message for wrong arguments in Geoprocessor", {
  testthat::skip_on_travis()
  testthat::skip_on_cran()

  env <- rsaga.env(path = SAGA_PATH)

  params = list(ELEVATION = "dem.sgrd",
                SLOPES = "slope.sgrd",
                ASPECT = "aspect.sgrd")

  expect_error(rsaga.geoprocessor(lib = "ta_morphometry", module = 0,
                     param = params, check.module.exists=FALSE,
                     env = env),
               regexp = "^.*Wrong paramters used.*$")
})

test_that("rsaga.env forwards root to rsaga.get.modules.path on Unix", {
  testthat::skip_if_not_installed("testthat", "3.2.0")

  tmp <- tempfile("rsaga_env_root_")
  bin_dir <- file.path(tmp, "bin")
  lib_dir <- file.path(tmp, "lib", "saga")
  empty_dir <- file.path(tmp, "empty")
  dir.create(bin_dir, recursive = TRUE)
  dir.create(lib_dir, recursive = TRUE)
  dir.create(empty_dir, recursive = TRUE)
  file.create(file.path(bin_dir, "saga_cmd"))
  file.create(file.path(lib_dir, "libio_gdal.so"))
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  old_saga_mlb <- Sys.getenv("SAGA_MLB", unset = NA)
  on.exit(
    if (is.na(old_saga_mlb)) Sys.unsetenv("SAGA_MLB") else Sys.setenv(SAGA_MLB = old_saga_mlb),
    add = TRUE
  )
  Sys.unsetenv("SAGA_MLB")

  orig_dir_exists <- base::dir.exists
  testthat::local_mocked_bindings(
    Sys.info = function() c(sysname = "Linux"),
    dir.exists = function(paths) {
      if (all(grepl("^/usr", paths))) return(FALSE)
      orig_dir_exists(paths)
    },
    .package = "base"
  )

  env <- rsaga.env(path = bin_dir, root = tmp, workspace = tmp, version = NA)
  expect_equal(env$path, bin_dir)
  expect_equal(env$modules, lib_dir)

  expect_error(
    rsaga.get.modules.path(sysname = "Linux", saga.path = bin_dir, root = empty_dir, cmd = "saga_cmd"),
    "SAGA modules not found"
  )

  orig_list_files <- base::list.files
  testthat::local_mocked_bindings(
    list.files = function(path = ".", ...) {
      if (identical(path, "/usr")) return(character(0))
      orig_list_files(path = path, ...)
    },
    .package = "base"
  )
  expect_error(
    rsaga.get.modules.path(sysname = "Linux", saga.path = bin_dir, cmd = "saga_cmd"),
    "SAGA modules not found"
  )
})
