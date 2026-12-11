// Select a cross-section from the independently sourced historical panel.
const requestedYear = new URLSearchParams(location.search).get("year");
const panelYear = Object.hasOwn(HISTORICAL_PANEL, requestedYear) ? requestedYear : "2014";
const CDR_COUNTRIES = HISTORICAL_PANEL[panelYear].countries.map(country => ({
  ...country,
  flag: String.fromCodePoint(...Array.from(country.code, c => c.charCodeAt(0) + 127397)),
  cdr: [country.C, country.D, country.R, country.N].every(Number.isFinite)
    ? olsGHat(country) : null
}));
const annualIncomes = CDR_COUNTRIES.map(c => c.gdp);
const annualMin = Math.min(...annualIncomes);
const annualMax = Math.max(...annualIncomes);
function annualGDP(g) { return inverseGDP(g, annualMax, annualMin); }

function mountPanelYear() {
  const select = document.getElementById("panelYear");
  for (const year of Object.keys(HISTORICAL_PANEL)) select.add(new Option(year, year));
  select.value = panelYear;
  select.addEventListener("change", () => {
    const url = new URL(location.href);
    url.searchParams.set("year", select.value);
    location.assign(url);
  });
}
