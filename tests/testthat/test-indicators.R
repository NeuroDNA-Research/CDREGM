# The bundled indicators panel: structure and fidelity to the published
# 2014 CDR workbook.

test_that("indicators is a balanced 79 x 1995-2024 panel", {
  expect_equal(nrow(indicators), 79L * 30L)
  expect_equal(sort(unique(indicators$year)), 1995:2024)
  expect_false(anyDuplicated(indicators[c("iso2c", "year")]) > 0)
  expect_setequal(unique(indicators$iso2c),
                  ifelse(is.na(countries$code), "NA", countries$code))
})

test_that("governance inputs are within-year ranks 1..79 (1 = best)", {
  for (v in c("democracy_rank", "corruption_rank")) {
    r <- tapply(indicators[[v]], indicators$year, range)
    expect_true(all(vapply(r, function(x) x[1] == 1L && x[2] <= 79L,
                           logical(1))), info = v)
  }
  y14 <- indicators[indicators$year == 2014, ]
  expect_equal(sort(y14$democracy_rank), 1:79)
})

test_that("derived columns follow the workbook formulas", {
  i <- indicators
  expect_equal(i$capitalization_pc, i$capitalization / i$population)
  expect_equal(i$natural_resources_pc, i$natural_resources * i$gdp_pc / 100)
  expect_equal(i$gdp, i$gdp_pc * i$population)
})

test_that("cdr_build_panel(2014) reproduces the published workbook", {
  p <- cdr_build_panel(year = 2014)
  ar <- p[p$iso2c == "AR", ]
  us <- p[p$iso2c == "US", ]
  # Values from '2014 CDR data - for 79 countries.xlsx', columns N, O, P, R
  expect_equal(ar$C_std, 4.3615960216805303e-3, tolerance = 1e-12)
  expect_equal(ar$D_std, 1 / 3, tolerance = 1e-12)
  expect_equal(ar$R_std, 0.17948717948717949, tolerance = 1e-12)
  expect_equal(ar$N_std, 3.4915350433976103e-2, tolerance = 1e-12)
  expect_equal(us$C_std, 0.4449694084210909, tolerance = 1e-12)
  expect_equal(us$D_std, 0.83333333333333337, tolerance = 1e-12)
  expect_equal(us$R_std, 0.82051282051282048, tolerance = 1e-12)
  expect_equal(us$CDR, 0.30425258695459206, tolerance = 1e-12)
})

test_that("standardization is per year and D/R point the right way", {
  p <- cdr_build_panel()
  for (v in c("C_std", "D_std", "R_std")) {
    r <- tapply(p[[v]], p$year, range, na.rm = TRUE)
    expect_true(all(vapply(r, function(x) x[1] == 0 && x[2] == 1,
                           logical(1))), info = v)
  }
  expect_true(all(p$D_std[p$democracy_rank == 1L] == 1))
  expect_true(all(p$R_std[p$corruption_rank == 1L] == 1))
})

test_that("audited corrections are applied", {
  kr <- indicators[indicators$iso2c == "KR" & indicators$year >= 2017, ]
  expect_true(all(kr$population > 5e7))
  expect_false(anyNA(kr$capitalization))
  expect_true(all(indicators$capitalization_source %in%
                    c("workbook", "wdi", "supplement", NA)))
  expect_identical(is.na(indicators$capitalization),
                   is.na(indicators$capitalization_source))
})
