test_that("write.config.SIPNET", {
  pth <- withr::local_tempdir()

  event_lines <- "2025 1 irrig 0 1"
  event_src_path <- file.path(pth, "events-a.in")
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  writeLines(event_lines, con = event_src_path)

  s <- PEcAn.settings::as.Settings(
    list(
      outdir = file.path(pth, "out"),
      rundir = file.path(pth, "run"),
      pfts = list(pft1 = list()),
      model = list(binary = "", revision = ""),
      run = list(
        site = list(name = "site1", lat = 40, lon = -88),
        inputs = list(
          met = list(path = ""),
          events = list(path = event_src_path)
        ),
        start.date = "2025-01-01",
        end.date = "2025-01-02"
      ),
      host = list(
        name = "",
        outdir = file.path(pth, "out"),
        rundir = file.path(pth, "run")
      )
    )
  )

  res <- write.config.SIPNET(
    defaults = list(pft1 = list(constants = list(SLA = 2.0))),
    trait.values = list(pft1 = list(Amax = 5, AmaxFrac = 0.99, leafC = 47)),
    settings = s,
    run.id = "run1"
  )

  # events file correctly copied
  expect_match(
    readLines(file.path(pth, "run", "run1", "events.in")),
    event_lines,
    fixed = TRUE,
    all = TRUE
  )

  # (at least some) parameters updated
  param_result <- readLines(file.path(pth, "run", "run1", "sipnet.param"))
  expect_match(
    param_result,
    "aMax 10", # this is Amax * SLA,
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    param_result,
    "aMaxFrac 0.99", # raw template had 0.76
    fixed = TRUE,
    all = FALSE
  )
  # leaf C specific weight is leafC / SLA, with units converted to g C/m2 leaf
  expect_match(
    param_result,
    "leafCSpWt 235 ", # space at end to catch unit errors (eg fail on 23500)
    fixed = TRUE,
    all = FALSE
  )

  # constants still apply if no traits were sampled, as for older sets with env
  dir.create(file.path(pth, "run", "run2"))
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list(AmaxFrac = 0.5))),
    trait.values = list(),
    settings = s,
    run.id = "run2"
  )
  expect_match(
    readLines(file.path(pth, "run", "run2", "sipnet.param")),
    "aMaxFrac 0.5", # raw template had 0.76
    fixed = TRUE,
    all = FALSE
  )

})

test_that("write.config.SIPNET plantStorageNInit precedence in v2", {
  pth <- withr::local_tempdir()
  dir.create(file.path(pth, "run", "run_v2_default"), recursive = TRUE)

  s_v2 <- PEcAn.settings::as.Settings(
    list(
      outdir = file.path(pth, "out"),
      rundir = file.path(pth, "run"),
      pfts = list(pft1 = list()),
      model = list(binary = "", revision = "2.0"),
      run = list(
        site = list(name = "site1", lat = 40, lon = -88),
        inputs = list(met = list(path = "")),
        start.date = "2025-01-01",
        end.date = "2025-01-02"
      ),
      host = list(
        name = "",
        outdir = file.path(pth, "out"),
        rundir = file.path(pth, "run")
      )
    )
  )

  # 1. Default template value (5.0) is preserved without events file or special computation
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list())),
    trait.values = list(pft1 = list()),
    settings = s_v2,
    run.id = "run_v2_default"
  )
  p <- utils::read.table(file.path(pth, "run", "run_v2_default", "sipnet.param"))
  expect_equal(p[p[[1]] == "plantStorageNInit", 2], 5)

  # 2. Overriding via IC (including an intentional zero) is respected
  dir.create(file.path(pth, "run", "run_v2_ic_zero"), recursive = TRUE)
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list())),
    trait.values = list(pft1 = list()),
    settings = s_v2,
    run.id = "run_v2_ic_zero",
    IC = list(plantStorageNInit = 0)
  )
  param_ic_zero <- readLines(file.path(pth, "run", "run_v2_ic_zero", "sipnet.param"))
  expect_match(param_ic_zero, "plantStorageNInit 0", fixed = TRUE, all = FALSE)

  # 3. Explicit IC value non-zero
  dir.create(file.path(pth, "run", "run_v2_ic_val"), recursive = TRUE)
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list())),
    trait.values = list(pft1 = list()),
    settings = s_v2,
    run.id = "run_v2_ic_val",
    IC = list(plantStorageNInit = 12.5)
  )
  param_ic_val <- readLines(file.path(pth, "run", "run_v2_ic_val", "sipnet.param"))
  expect_match(param_ic_val, "plantStorageNInit 12.5", fixed = TRUE, all = FALSE)
})



test_that("update_flag_lines", {
  txt <- c("!comment", "NITROG = 0", "GDD = 1")

  # existing lines updated, new lines added
  expect_equal(
    update_flag_lines(txt, c(GDD = 0)),
    c("!comment", "NITROG = 0", "GDD = 0")
  )
  expect_equal(
    update_flag_lines(txt, c(new_flag = 0, NITROG = "1")),
    c("!comment", "NITROG = 1", "GDD = 1", "new_flag = 0")
  )

  # empty flags return input
  expect_equal(txt, update_flag_lines(txt, c()))
  expect_equal(txt, update_flag_lines(txt, NULL))

  # unnamed arguments ignored
  expect_equal(txt, update_flag_lines(txt, c("unnamed")))
  expect_equal(
    update_flag_lines(txt, c(1, GDD = 0)),
    c("!comment", "NITROG = 0", "GDD = 0")
  )
})

test_that("leafNResorptionFrac trait reaches the v2 param file", {
  pth <- withr::local_tempdir()
  event_src_path <- file.path(pth, "events-a.in")
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  writeLines("2025 1 irrig 0 1", con = event_src_path)

  s <- PEcAn.settings::as.Settings(
    list(
      outdir = file.path(pth, "out"),
      rundir = file.path(pth, "run"),
      pfts = list(pft1 = list()),
      model = list(binary = "", revision = "v2.2.0"),
      run = list(
        site = list(name = "site1", lat = 40, lon = -88),
        inputs = list(
          met = list(path = ""),
          events = list(path = event_src_path)
        ),
        start.date = "2025-01-01",
        end.date = "2025-01-02"
      ),
      host = list(
        name = "",
        outdir = file.path(pth, "out"),
        rundir = file.path(pth, "run")
      )
    )
  )

  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list(SLA = 2.0))),
    trait.values = list(pft1 = list(leafNResorptionFrac = 0.6)),
    settings = s,
    run.id = "run1"
  )

  param_result <- readLines(file.path(pth, "run", "run1", "sipnet.param"))
  expect_match(param_result, "leafNResorptionFrac 0.6", fixed = TRUE, all = FALSE)
})

test_that("stem and root respiration are written as per year rates", {
  pth <- withr::local_tempdir()
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  s <- PEcAn.settings::as.Settings(list(
    outdir = file.path(pth, "out"), rundir = file.path(pth, "run"),
    pfts = list(pft1 = list()),
    model = list(binary = "", revision = "v2.2.0"),
    run = list(site = list(name = "site1", lat = 40, lon = -88),
               inputs = list(met = list(path = "")),
               start.date = "2025-01-01", end.date = "2025-01-02"),
    host = list(name = "", outdir = file.path(pth, "out"), rundir = file.path(pth, "run"))
  ))
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list(SLA = 2.0))),
    trait.values = list(pft1 = list(stem_respiration_rate = 1, root_respiration_rate = 10)),
    settings = s, run.id = "run1"
  )
  p <- utils::read.table(file.path(pth, "run", "run1", "sipnet.param"), stringsAsFactors = FALSE)
  param_value <- function(name) p[p[[1]] == name, 2]

  # 1 umol CO2 kg-1 s-1 is 12.01e-9 g C g-1 s-1; sipnet's year is 365 days.
  # template Q10s (2.0 veg, 2.6 fine root) take the 25 C rates to 0 C
  g_per_year <- 12.01e-9 * 86400 * 365
  expect_equal(param_value("baseVegResp"), 1 * g_per_year * 2.0^(-2.5))
  expect_equal(param_value("baseFineRootResp"), 10 * g_per_year * 2.6^(-2.5))
})
test_that("leaf carbon from a poolinitcond file sets the initial leaf pool", {
  pth <- withr::local_tempdir()
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)

  ic_path <- file.path(pth, "ic.nc")
  time_dim <- ncdf4::ncdim_def("time", "days since 2025-01-01", 0)
  leaf_var <- ncdf4::ncvar_def("leaf_carbon_content", "kg C m-2", time_dim)
  nc <- ncdf4::nc_create(ic_path, leaf_var)
  ncdf4::ncvar_put(nc, leaf_var, 0.1)
  ncdf4::nc_close(nc)

  s <- PEcAn.settings::as.Settings(
    list(
      outdir = file.path(pth, "out"),
      rundir = file.path(pth, "run"),
      pfts = list(pft1 = list()),
      model = list(binary = "", revision = "2.0"),
      run = list(
        site = list(name = "site1", lat = 40, lon = -88),
        inputs = list(met = list(path = ""), poolinitcond = list(path = ic_path)),
        # inside the template leaf on window, so laiInit is not zeroed
        start.date = "2025-07-01",
        end.date = "2025-07-02"
      ),
      host = list(
        name = "",
        outdir = file.path(pth, "out"),
        rundir = file.path(pth, "run")
      )
    )
  )
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list())),
    trait.values = list(pft1 = list(SLA = 20, leafC = 45)),
    settings = s,
    run.id = "run1"
  )

  p <- utils::read.table(file.path(pth, "run", "run1", "sipnet.param"))
  pval <- function(name) p[p[[1]] == name, 2]
  # sipnet initializes leaf C as laiInit * leafCSpWt (g C m-2);
  # tolerance covers the rounding when sipnet.param is written
  expect_equal(pval("laiInit") * pval("leafCSpWt"), 100, tolerance = 1e-6)
})

test_that("allocations that sum to 1 reach sipnet.param exactly", {
  # these sum to exactly 1 in double, but at 15 digits they sum past 1
  # and sipnet exits
  leaf <- 0.25758166726134457
  wood <- 0.4742485584847288
  root <- 0.26816977425392663
  pth <- withr::local_tempdir()
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  s <- PEcAn.settings::as.Settings(list(
    outdir = file.path(pth, "out"), rundir = file.path(pth, "run"),
    pfts = list(pft1 = list()),
    model = list(binary = "", revision = "v2.2.0"),
    run = list(site = list(name = "site1", lat = 40, lon = -88),
               inputs = list(met = list(path = "")),
               start.date = "2025-01-01", end.date = "2025-01-02"),
    host = list(name = "", outdir = file.path(pth, "out"), rundir = file.path(pth, "run"))
  ))
  # one value each way it can arrive: a trait, an xml constant (a string),
  # and a constant set from R
  write.config.SIPNET(
    defaults = list(pft1 = list(constants = list(
      root_allocation_fraction = "0.26816977425392663",
      leaf_allocation_fraction = leaf
    ))),
    trait.values = list(pft1 = list(wood_allocation_fraction = wood)),
    settings = s, run.id = "run1"
  )
  p <- utils::read.table(file.path(pth, "run", "run1", "sipnet.param"))
  alloc <- p[match(c("leafAllocation", "woodAllocation", "fineRootAllocation"), p[[1]]), 2]
  # not expect_equal, whose tolerance would pass the 15 digit values
  expect_identical(alloc, c(leaf, wood, root))
})

minimal_v2_settings <- function(pth) {
  dir.create(file.path(pth, "run", "run1"), recursive = TRUE)
  PEcAn.settings::as.Settings(list(
    outdir = file.path(pth, "out"), rundir = file.path(pth, "run"),
    pfts = list(veg = list(), soil = list()),
    model = list(binary = "", revision = "v2.2.0"),
    run = list(site = list(name = "site1", lat = 40, lon = -88),
               inputs = list(met = list(path = "")),
               start.date = "2025-01-01", end.date = "2025-01-02"),
    host = list(name = "", outdir = file.path(pth, "out"), rundir = file.path(pth, "run"))
  ))
}

test_that("a soil PFT does not reset leaf parameters set from the vegetation PFT", {
  veg <- list(leafC = 47)
  soil <- list(som_respiration_rate = 1)
  leafCSpWt <- function(trait.values) {
    pth <- withr::local_tempdir()
    write.config.SIPNET(
      # SLA as a constant is applied with every PFT's traits
      defaults = list(veg = list(constants = list(SLA = 20))),
      trait.values = trait.values,
      settings = minimal_v2_settings(pth), run.id = "run1"
    )
    p <- utils::read.table(file.path(pth, "run", "run1", "sipnet.param"))
    p[p[[1]] == "leafCSpWt", 2]
  }

  # 0.47 g C / g leaf / 20 m2 / kg leaf = 23.5 g C / m2 leaf. With the soil PFT
  # last it used to be recalculated from the fallback leafC of 0.48, giving 24
  expect_equal(leafCSpWt(list(veg = veg, soil = soil)), 23.5)
  expect_equal(leafCSpWt(list(soil = soil, veg = veg)), 23.5)
})

test_that("a trait given for more than one PFT is an error", {
  pth <- withr::local_tempdir()
  logged <- NULL
  local_mocked_bindings(
    logger.error = function(...) logged <<- paste(...),
    .package = "PEcAn.logger"
  )
  res <- write.config.SIPNET(
    defaults = list(veg = list(constants = list())),
    trait.values = list(veg = list(SLA = 20, leafC = 47), soil = list(SLA = 15)),
    settings = minimal_v2_settings(pth), run.id = "run1"
  )
  expect_match(logged, '"SLA" in PFTs "veg", "soil"', fixed = TRUE)
  expect_null(res)
  # stops this run only, before writing any of its files
  expect_length(list.files(file.path(pth, "run", "run1")), 0)
})
