# Website observations, 1995–2016

Run `Rscript web/data/build-panel.R` from the package root to regenerate the browser data. The export uses the reconstructed 1995–2015 observations in `data-raw/indicator_inputs.csv`. Field definitions and links are in `data-raw/historical_sources.csv`. The two disputed Dominican Republic capitalization observations are omitted.

2014 is the exception: it uses the original 2014 CDR workbook inputs from the published model, taken from the package's `data/indicators.rda`. Those GDP figures are the workbook's PPP series, not constant 2021 dollars, and democracy and corruption are the workbook ranks. With these inputs the 2014 fit reproduces the published coefficients.

The independent 2016 snapshot supplies the same raw fields and units. GDP per person uses constant 2021 international dollars. Market capitalization uses current US dollars. Population is in persons and resource rents are a percentage of GDP. Empty cells denote missing observations.

- [World Bank WDI 2016 download](https://api.worldbank.org/v2/country/all/indicator/NY.GDP.PCAP.PP.KD;CM.MKT.LCAP.CD;SP.POP.TOTL;NY.GDP.TOTL.RT.ZS?source=2&date=2016&format=json&per_page=20000)
- [World Bank December 2020 archive, capitalization in 2016](https://api.worldbank.org/v2/sources/57/country/all/series/CM.MKT.LCAP.CD/time/YR2016/version/202012/data?format=json&per_page=500)
- [EIU overall democracy score, Gapminder compilation, original EIU input tab](https://docs.google.com/spreadsheets/d/1d0noZrwAWxNBTDSfDgG06_aLGWUz4R6fgDhRaUZbDzE/edit)
- [Transparency International CPI, QoG January 2026 time series, ti_cpi](https://www.qogdata.pol.gu.se/data/qog_std_ts_jan26.csv)
