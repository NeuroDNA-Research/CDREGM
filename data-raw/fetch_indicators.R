# Downloads a live CDR panel (World Bank WDI/WGI + V-Dem) in the paper
# format of the bundled `indicators` dataset, for sensitivity analysis.
#
#   source("data-raw/fetch_indicators.R")
#
# NOTE: the bundled data/indicators.rda is built from the yearly CDR
# workbooks by data-raw/cdr_workbooks.R.  This script does NOT overwrite it;
# it writes data-raw/indicators_live.rds.  The live sources substitute
# modern constructs (V-Dem, WGI Control of Corruption, WDI constant-PPP GDP)
# for the workbook ones, so values differ even though types/calculations
# match.
#
# Requires: wbstats, vdemdata (see data-raw/indicator_sources.R)

pkgload::load_all()

live <- cdr_historical_panel(start_year = 1996, refresh = TRUE)

message("Downloaded ", nrow(live), " rows x ", ncol(live), " columns; years ",
        paste(range(live$year), collapse = "-"))
saveRDS(live, "data-raw/indicators_live.rds")
message("Saved to data-raw/indicators_live.rds")
