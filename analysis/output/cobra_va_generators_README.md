# COBRA run for Virginia data-center generators (comparison with Han et al.)

Run 29 November 2026 in EPA COBRA Web Edition (cobra.epa.gov; COBRA v5.0, 2023 data), by hand through the browser.

- Scenario: 10% of each locality's permitted annual limits (`cobra_va_generators_inputs.csv`), entered as increases in tons
  under sector "Fuel Combustion: Industrial", one row per locality. PM2.5 uses the PM10 limit where a permit sets no PM2.5
  limit, as analysis/05_va_permits.R does. Totals: NOx 1,461.3, PM2.5 89.3, VOC 209.7 short tons. No SO2. Discount rate 2%.
- Result (contiguous US, per year): PM2.5 deaths 7.50 (low) to 16.29 (high); ozone deaths 9.28 long-term + 0.42 short-term;
  total 17.2 to 26.0. Health value $281 M to $409 M (2023 dollars): PM2.5 $115-243 M, ozone $158 M.
- Virginia only: PM2.5 deaths 1.96 to 4.25, ozone 2.25. Maryland receives more (2.34 to 5.05 PM2.5).
- Largest county change in annual PM2.5: about 0.024 ug/m3 (Montgomery MD, Loudoun, Fairfax City); ozone about 0.15 ppb.
- This tool, same emissions: 3.62 deaths/yr (Krewski), PM2.5 only.

State totals are in `cobra_va_generators_states.csv` (summed from COBRA's county results). The first run of the day used
PM2.5 limits only (84.9 short tons) and gave 7.3 to 16 PM2.5 deaths; the figures above supersede it.

County results are in `cobra_va_generators_counties.csv` (3,108 counties, sorted by PM2.5 deaths), taken from COBRA's own
"All results" export of this run. Values are increases (COBRA reports them as negative benefits). The export's PM2.5
mortality columns include infant deaths; here they are shown separately, so `pm25_deaths_low`/`high` are adult all-cause deaths.
