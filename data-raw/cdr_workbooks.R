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
raw$democracy_rank <- .rank_by_year(raw$democracy_score, raw$year)
raw$corruption_rank <- .rank_by_year(raw$corruption_score, raw$year)
raw$capitalization_source <- raw$capitalization_source_detail
historical <- raw$year <= 2015 & !is.na(raw$capitalization)
raw$capitalization_source[historical] <- ifelse(
  startsWith(raw$capitalization_source_detail[historical], "WDI"), "wdi", "supplement")
indicators <- .cdr_derive(raw)[c(
  "iso2c", "year", "gdp_pc", "gdp", "capitalization", "capitalization_pc",
  "democracy_rank", "corruption_rank", "natural_resources", "natural_resources_pc",
  "population", "capitalization_source", "carried_from_2014")]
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
  "Dominican Republic 1997 and 1999 capitalization figures are disputed historical WDI archive entries.")
save(indicators, file = "data/indicators.rda", compress = "xz")
