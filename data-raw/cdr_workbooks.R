# Rebuild the bundled indicators from the canonical country-year inputs.
# Run from the package root with Rscript data-raw/cdr_workbooks.R.
source("R/cdr_tier6_utils.R")
raw <- read.csv("data-raw/indicator_inputs.csv", na.strings = "",
                stringsAsFactors = FALSE)
load("data/countries.rda")
codes <- countries$code
codes[is.na(codes)] <- "NA"  # Namibia
stopifnot(nrow(raw) == 79L * 30L, !anyDuplicated(raw[c("iso2c", "year")]),
          setequal(raw$iso2c, codes), setequal(raw$year, 1995:2024),
          all(raw$population > 0), all(raw$gdp_pc > 0),
          identical(is.na(raw$capitalization), is.na(raw$capitalization_source_detail)))
# Scores are oriented so higher is better, including the negated legacy ranks.
for (measure in c("democracy_measure", "corruption_measure")) {
  stopifnot(all(tapply(raw[[measure]], raw$year, function(x) length(unique(x))) == 1L))
}
# 2014 is the published model's year: replace the reconstructed inputs with
# the original 2014 CDR workbook so the bundled data reproduces the paper.
wb_dir <- file.path(tempdir(), "cdr_hist")
dir.create(wb_dir, showWarnings = FALSE)
utils::unzip("CDR historic data for 79 countries 1995-2016.zip", exdir = wb_dir)
wb_file <- list.files(wb_dir, "^2014 CDR data - for 79 countries\\.xlsx$",
                      full.names = TRUE, recursive = TRUE)
stopifnot(length(wb_file) == 1L)
wb <- readxl::read_excel(wb_file, sheet = 1, col_names = FALSE,
                         col_types = "text", .name_repair = "minimal")
wb_hdr <- trimws(as.character(unlist(wb[1, ])))
wb_col <- function(h) which(startsWith(wb_hdr, h))[1]
wb_num <- function(h) as.numeric(wb[[wb_col(h)]][2:80])
wb_exact <- function(h) as.numeric(wb[[which(wb_hdr == h)[1]]][2:80])
wb14 <- data.frame(
  iso2c             = codes[match(trimws(wb[[1]][2:80]), countries$country)],
  gdp_pc            = wb_num("Real per capital GDPppp"),
  capitalization    = wb_num("Capitalization"),
  democracy_rank    = wb_num("Democracy Rank"),
  corruption_rank   = wb_num("Corruption Rank"),
  natural_resources = wb_num("Natural resources rents (% of G)"),
  population        = wb_num("Population"),
  C = wb_exact("C"), D = wb_exact("D"), R = wb_exact("R"), N = wb_exact("N"),
  stringsAsFactors = FALSE)
stopifnot(!anyNA(wb14$iso2c), !anyNA(wb14$capitalization))
wb14$natural_resources[is.na(wb14$natural_resources)] <- 0  # Singapore; Excel reads blank as 0
r14 <- which(raw$year == 2014L)
m14 <- match(raw$iso2c[r14], wb14$iso2c)
for (v in c("gdp_pc", "capitalization", "natural_resources", "population"))
  raw[[v]][r14] <- wb14[[v]][m14]
raw$population <- as.integer(round(raw$population))
raw$democracy_score[r14]  <- -wb14$democracy_rank[m14]   # ranks: lower is better
raw$corruption_score[r14] <- -wb14$corruption_rank[m14]
raw$democracy_measure[r14]  <- "CDR 2014 workbook rank"
raw$corruption_measure[r14] <- "CDR 2014 workbook rank"
raw$capitalization_source_detail[r14] <- "CDR 2014 workbook"

raw$democracy_rank <- .rank_by_year(raw$democracy_score, raw$year)
raw$corruption_rank <- .rank_by_year(raw$corruption_score, raw$year)
raw$capitalization_source <- raw$capitalization_source_detail
historical <- raw$year <= 2015 & !is.na(raw$capitalization)
raw$capitalization_source[historical] <- ifelse(
  startsWith(raw$capitalization_source_detail[historical], "WDI"), "wdi", "supplement")
raw$capitalization_source[r14] <- "workbook"
indicators <- .cdr_derive(raw)[c(
  "iso2c", "year", "gdp_pc", "gdp", "capitalization", "capitalization_pc",
  "democracy_rank", "corruption_rank", "natural_resources", "natural_resources_pc",
  "population", "capitalization_source", "carried_from_2014")]
# The 2014 slice must reproduce the published workbook's C, D, R and N.
p14 <- indicators[indicators$year == 2014L, ]
w14 <- wb14[match(p14$iso2c, wb14$iso2c), ]
mm  <- function(v) (v - min(v)) / diff(range(v))
stopifnot(
  isTRUE(all.equal(mm(p14$capitalization_pc),    w14$C, tolerance = 1e-10)),
  isTRUE(all.equal(mm(-p14$democracy_rank),      w14$D, tolerance = 1e-10)),
  isTRUE(all.equal(mm(-p14$corruption_rank),     w14$R, tolerance = 1e-10)),
  isTRUE(all.equal(mm(p14$natural_resources_pc), w14$N, tolerance = 1e-10)))

attr(indicators, "sources") <- c(
  gdp_pc = "1995-2015: WDI NY.GDP.PCAP.PP.KD, constant 2021 international dollars. 2016-2024: original workbook PPP GDP per capita.",
  population = "1995-2015: WDI SP.POP.TOTL. 2016-2024: corrected workbook panel.",
  capitalization = "1995-2015: current and archived WDI CM.MKT.LCAP.CD, Nasdaq Baltic and Vietnam STC. See indicator_inputs.csv for individual sources. 2016-2024: previously audited workbook data and fills.",
  democracy_rank = "Historical EIU where published, V-Dem electoral democracy in other years. From 2016: workbook ranks.",
  corruption_rank = "Historical Transparency International CPI, then workbook ranks.",
  natural_resources = "1995-2015: WDI NY.GDP.TOTL.RT.ZS. From 2016: workbook 2014 baseline.",
  gdp = "GDP per capita times population.",
  capitalization_pc = "Market capitalization divided by population.",
  natural_resources_pc = "Resource rents as percent of GDP times PPP GDP per capita divided by 100.")
attr(indicators, "notes") <- c(
  "GDP sources change in 2016 and workbook GDP vintages change in 2017. Growth across those boundaries mixes vintages.",
  "Only the 2016 non-GDP workbook inputs are flagged as carried from 2014. Rents retain the workbook baseline throughout 2016-2024.",
  "Rank 1 is best among available observations. Ties take the minimum rank. CPI coverage varies and its methodology changed in 2012.",
  "2014 holds the original 2014 CDR workbook inputs (the published model), not the reconstructed historical series; growth into and out of 2014 mixes sources.",
  "Dominican Republic 1997 and 1999 capitalization figures are disputed historical WDI archive entries.")
save(indicators, file = "data/indicators.rda", compress = "xz")
