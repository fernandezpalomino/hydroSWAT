# =============================================================================
# Family: Parameter management
# SWAT parameter querying and editing
# - get_swat_parameters()
# - change_parameter()
# - change_multiple_parameters()
# - split_swat_parameters()
# =============================================================================

test_that("Parameter management workflow works as expected", {

  skip_on_cran()

  # ---------------------------------------------------------------------------
  # Common setup
  # ---------------------------------------------------------------------------
  tmpdir <- tempdir()
  get_swat_example(tmpdir)
  old_wd <- getwd()
  setwd(file.path(tmpdir, "TxtInOut"))
  on.exit(setwd(old_wd), add = TRUE)

  # ---------------------------------------------------------------------------
  # get_swat_parameters()
  # ---------------------------------------------------------------------------
  params <- get_swat_parameters()

  expect_s3_class(params, "tbl_df")
  expect_true(all(c(
    "component", "parameter", "line", "start", "stop", "format", "description"
  ) %in% names(params)))

  expect_true(any(params$component == ".gw"))
  expect_true(any(params$parameter == "GW_DELAY"))

  expect_error(
    get_swat_parameters(version = "INVALID"),
    "should be one of"
  )

  # ---------------------------------------------------------------------------
  # change_parameter(): basic validation
  # ---------------------------------------------------------------------------
  expect_error(
    change_parameter(
      parameter = "GW_DELAY",
      value = 30,
      method = "v"
    ),
    "component"
  )

  expect_error(
    change_parameter(
      component = ".gw",
      value = 30,
      method = "v"
    ),
    "parameter"
  )

  expect_error(
    change_parameter(
      component = ".gw",
      parameter = "GW_DELAY",
      value = "a",
      method = "v"
    ),
    "numeric"
  )

  expect_error(
    change_parameter(
      component = ".gw",
      parameter = "GW_DELAY",
      value = 2,
      method = "r"
    ),
    "between -1 and 1"
  )

  # ---------------------------------------------------------------------------
  # change_parameter(): successful execution (global)
  # ---------------------------------------------------------------------------
  out <- change_parameter(
    component = ".gw",
    parameter = "GW_DELAY",
    value     = 30,
    method    = "v"
  )

  expect_s3_class(out, "changed_parameter")
  expect_equal(out$component, ".gw")
  expect_equal(out$parameter, "GW_DELAY")
  expect_true(length(out$files) > 0)

  # ---------------------------------------------------------------------------
  # change_parameter(): subbasin filtering
  # ---------------------------------------------------------------------------
  out_sub <- change_parameter(
    subbasins = 1,
    component = ".mgt",
    parameter = "CN2",
    value     = 0.1,
    method    = "r"
  )

  expect_s3_class(out_sub, "changed_parameter")
  expect_true(all(substr(out_sub$files, 1, 5) == "00001"))

  expect_error(
    change_parameter(
      subbasins = "A",
      component = ".mgt",
      parameter = "CN2",
      value     = 0.1,
      method    = "r"
    ),
    "numeric vector"
  )

  # ---------------------------------------------------------------------------
  # change_parameter(): special components
  # ---------------------------------------------------------------------------
  expect_error(
    change_parameter(
      component = ".wgn",
      parameter = "TMPMX",
      value     = 10,
      method    = "v"
    ),
    "method must be 'r'"
  )

  expect_error(
    change_parameter(
      component = "plant.dat",
      parameter = "BIO_E",
      value     = 5,
      method    = "v"
    ),
    "plant_type"
  )

  # ---------------------------------------------------------------------------
  # change_multiple_parameters()
  # ---------------------------------------------------------------------------
  param_info <- tibble::tibble(
    component = c(".gw", ".mgt"),
    parameter = c("GW_DELAY", "CN2"),
    value     = c(20, 0.05),
    method    = c("v", "r")
  )

  res_multi <- change_multiple_parameters(param_info)

  expect_type(res_multi, "list")
  expect_length(res_multi, 2)
  expect_true(all(vapply(res_multi, inherits, logical(1), "changed_parameter")))

  expect_error(
    change_multiple_parameters("not_a_df"),
    "must be a data frame"
  )

  expect_error(
    change_multiple_parameters(
      tibble::tibble(component = ".gw")
    ),
    "Missing required columns"
  )

  # ---------------------------------------------------------------------------
  # split_swat_parameters()
  # ---------------------------------------------------------------------------
  sample <- data.frame(
    GW_DELAY = 1:10,
    CN2      = 11:20
  )

  splits <- split_swat_parameters(cores = 3, parameter_sample = sample)

  expect_type(splits, "list")
  expect_length(splits, 3)
  expect_equal(sum(vapply(splits, nrow, integer(1))), nrow(sample))
  expect_equal(do.call(rbind, splits), sample)

})

test_that("change_parameter('.pcp') scales only the target subbasin's column", {

  skip_on_cran()

  # ---------------------------------------------------------------------------
  # Setup: a fresh copy of the example project
  # ---------------------------------------------------------------------------
  tmpdir <- file.path(tempdir(), "pcp-column-order")
  get_swat_example(tmpdir, overwrite = TRUE)
  old_wd <- getwd()
  setwd(file.path(tmpdir, "TxtInOut"))
  on.exit(setwd(old_wd), add = TRUE)

  # In the example every station's position equals its subbasin number, which
  # hides a mix-up between the two. Swap the names of stations 2 and 3 in the
  # header, and point subbasins 2 and 3 at their new positions (IRGAGE), so
  # that subbasin 2 is read from position 3 and subbasin 3 from position 2.
  pcp_file <- "pcp1.pcp"
  l <- readLines(pcp_file)
  l[1] <- sub("pcp_00002,pcp_00003", "pcp_00003,pcp_00002", l[1], fixed = TRUE)
  writeLines(l, pcp_file)

  set_irgage <- function(sub_file, gage) {
    s <- readLines(sub_file)
    substr(s[7], 1, 16) <- sprintf("%16d", gage)
    writeLines(s, sub_file)
  }
  set_irgage("000020000.sub", 3L)
  set_irgage("000030000.sub", 2L)

  before <- read_pcp(pcp_file)
  g <- before$gauges
  expect_true(any(g$Subbasin != g$ID_swat))

  # ---------------------------------------------------------------------------
  # Scale precipitation of subbasin 2 by 1.5
  # ---------------------------------------------------------------------------
  change_parameter(
    subbasins = 2,
    component = ".pcp",
    parameter = "pcp",
    value     = 0.5,
    method    = "r"
  )

  after <- read_pcp(pcp_file)

  # Columns of read_pcp()$pcp are named by station, so the comparison does not
  # depend on positions.
  target <- "pcp_00002"
  others <- setdiff(g$Station, target)

  # The target series is scaled (files store one decimal).
  expect_true(all(abs(after$pcp[[target]] - before$pcp[[target]] * 1.5) <= 0.05 + 1e-8))

  # No other column changed.
  expect_equal(after$pcp[others], before$pcp[others])

})
