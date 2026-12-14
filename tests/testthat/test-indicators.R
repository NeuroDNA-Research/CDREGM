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
    r <- tapply(indicators[[v]], indicators$year, range, na.rm = TRUE)
    expect_true(all(vapply(r, function(x) x[1] == 1L && x[2] <= 79L,
                           logical(1))), info = v)
  }

})

test_that("derived columns follow the workbook formulas", {
  i <- indicators
  expect_equal(i$capitalization_pc, i$capitalization / i$population)
  expect_equal(i$natural_resources_pc, i$natural_resources * i$gdp_pc / 100)
  expect_equal(i$gdp, i$gdp_pc * i$population)
})

test_that("the historical series and retained workbook meet at 2016", {
  i <- indicators
  expect_identical(i$carried_from_2014, i$year == 2016L)
  dom <- subset(i, iso2c == "DO" & year == 1997)
  expect_equal(dom$population, 8174078)
  expect_equal(dom$capitalization, 140000000)
  expect_equal(sum(is.na(i$corruption_rank[i$year <= 2015])), 178)
  expect_equal(sum(is.na(i$capitalization[i$year <= 2015])), 86)
  expect_equal(nrow(subset(i, iso2c == "NA")), 30)
})

test_that("2014 is the original workbook and reproduces the published model", {
  i14 <- indicators[indicators$year == 2014L, ]
  expect_true(all(i14$capitalization_source == "workbook"))
  expect_false(anyNA(i14[c("gdp_pc", "capitalization", "democracy_rank",
                           "corruption_rank", "natural_resources")]))
  p <- cdr_build_panel(year = 2014)
  p$g <- cdr_standardize(p$gdp_pc)
  b <- coef(stats::lm(g ~ C_std + D_std + R_std + CDR + N_std, data = p))
  # Published: 1.53, 0.14, 0.23, -1.21, 0.38 (two decimals)
  expect_lt(max(abs(unname(b[-1]) - c(1.53, 0.14, 0.23, -1.21, 0.38))), 0.006)
})

test_that("standardization is per year and D/R point the right way", {
  p <- cdr_build_panel()
  for (v in c("C_std", "D_std", "R_std")) {
    r <- tapply(p[[v]], p$year, range, na.rm = TRUE)
    expect_true(all(vapply(r, function(x) x[1] == 0 && x[2] == 1,
                           logical(1))), info = v)
  }
  expect_true(all(p$D_std[p$democracy_rank == 1L] == 1))
  expect_true(all(p$R_std[p$corruption_rank %in% 1L] == 1))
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
