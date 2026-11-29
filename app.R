# =============================================================================
# Community Impact Check: data centers and other large electricity users (formerly "US large-load impact explorer")
# -----------------------------------------------------------------------------
# Enter the MW of a new electricity load and where it sits; get annual CO2, the
# downwind PM2.5 increment and attributable deaths (InMAP Source-Receptor
# Matrix), and water use on site and at the power plants.
#
# Reads data/app_data.rds, built by scripts/01-04 (see README.md).
# =============================================================================
suppressPackageStartupMessages({ library(shiny); library(bslib); library(leaflet); library(sf); library(DT) })
source("R/calc.R")
sf::sf_use_s2(FALSE)

DATA_FILE <- Sys.getenv("USLOAD_APP_DATA", unset = "data/app_data.rds")
app <- if (file.exists(DATA_FILE)) readRDS(DATA_FILE) else NULL
HV_FILE <- file.path(dirname(DATA_FILE), "harvard.rds")      # written by analysis/02_harvard_extension.R
hv <- if (file.exists(HV_FILE)) readRDS(HV_FILE) else NULL
CH_FILE <- file.path(dirname(DATA_FILE), "chen2026.rds")      # written by analysis/09_chen2026_comparison.R
ch <- if (file.exists(CH_FILE)) readRDS(CH_FILE) else NULL
OG_FILE <- file.path(dirname(DATA_FILE), "onsite_groups.rds")  # written by 04 after 03 --groups: who is exposed, for sources at the site
if (!is.null(app) && file.exists(OG_FILE)) app$og <- readRDS(OG_FILE)
VA_FILE <- file.path(dirname(DATA_FILE), "va_permits.rds")      # written by analysis/06_va_noise.R (after 05)
va <- if (file.exists(VA_FILE)) readRDS(VA_FILE) else NULL
FX_FILE <- file.path(dirname(DATA_FILE), "facilities.rds")    # written by scripts/17_facilities.R: open data center inventories
fx <- if (file.exists(FX_FILE)) readRDS(FX_FILE) else NULL
BG_FILE <- file.path(dirname(DATA_FILE), "bg_points.rds")     # written by scripts/15_bg_points.R: block-group population points
bgp <- if (file.exists(BG_FILE)) readRDS(BG_FILE) else NULL
PEOPLE_NOTE <- if (!is.null(bgp)) paste("People: American Community Survey 2019-2023 population of census block groups (2023 boundaries). Each block group's people are spread evenly over a disc of its land area,",
                                        "so where a ring is smaller than the block group the count is approximate.") else
  paste("People: a rough count from the population of the air model's grid cells (census counts of about 2010; cells of 1 km in cities and up to 48 km elsewhere), with people spread evenly inside each cell.",
        "Where a ring is smaller than the cell it sits in, treat the count as an order of magnitude.")
REPO <- "https://github.com/pdez90/us-load-impacts/blob/main/"
MAX_CELLS <- 15000        # most grid cells drawn at once; beyond this the map stays on counties

no_data_ui <- page_fillable(
  title = "Community Impact Check",
  card(card_header("No data yet"),
       p("This app needs ", code("data/app_data.rds"), ", which is built once from public data."),
       p("Run the four steps in ", code("README.md"), " (", code("scripts/01_download.sh"), " to ",
         code("scripts/04_bake_app_data.R"), "), commit ", code("data/app_data.rds"), " and redeploy.")))

if (!is.null(app)) {
  cty <- app$counties
  if (is.null(cty$state_name)) cty$state_name <- cty$state
  states <- sort(unique(cty$state_name))
  counties_in <- function(st) { i <- which(cty$state_name == st); i <- i[order(cty$name[i])]; setNames(cty$fips[i], cty$name[i]) }
  default_fips <- if ("51047" %in% cty$fips) "51047" else cty$fips[1]          # Culpeper County, VA: the worked example
  default_state <- cty$state_name[match(default_fips, cty$fips)]
  mixdf <- as.data.frame(app$mix)
  regions <- sort(unique(mixdf$subrgn))
  region_label <- function(r) {
    nm <- if ("srname" %in% names(mixdf)) mixdf$srname[match(r, mixdf$subrgn)] else NA
    ifelse(is.na(nm) | nm == r, r, paste0(r, " (", nm, ")"))
  }
  GROUP_LABELS <- c(Total = "Everyone", WhiteNoLat = "White, non-Latino", Black = "Black", Native = "Native American",
                    Asian = "Asian", Latino = "Latino")
  FUEL_COLS <- c(coal = "#4d4d4d", gas = "#e08214", oil = "#8c510a", nuclear = "#7b3294", hydro = "#2166ac",
                 biomass = "#66a61e", wind = "#80cdc1", solar = "#fdd835", geothermal = "#d6604d")
  PLANT_COLS <- c(COAL = "#4d4d4d", GAS = "#e08214", OIL = "#8c510a", NUCLEAR = "#7b3294", HYDRO = "#2166ac", BIOMASS = "#66a61e",
                  WIND = "#80cdc1", SOLAR = "#fdd835", GEOTHERMAL = "#d6604d", OFSL = "#999999", OTHF = "#999999")
  has_cells <- !is.null(app$cells); has_plants <- !is.null(app$plants)
  fuel_text <- function(m) {                                     # "67% gas, 29% coal, 3% oil"
    sh <- unlist(m[grep("^share_", names(m))]); names(sh) <- sub("share_", "", names(sh))
    sh <- sort(sh[is.finite(sh) & sh >= 0.02], decreasing = TRUE)
    if (!length(sh)) return("") else paste(sprintf("%.0f%% %s", 100 * sh, names(sh)), collapse = ", ")
  }
}

hv_ui <- function() {
  if (is.null(hv)) return(card(card_header("Not built yet"), p("Run the three commands under 'Reproducing and extending Guidi et al. (2026), the Harvard hyperscale paper' in README.md, then restart the app.")))
  tagList(
    div(style = "max-width: 1000px",
      h4("Guidi et al. (2026): replicating, then extending, their hyperscale data center study"),
      p("Guidi, Dominici and colleagues (Nature Sustainability, 2026) estimated the electricity use and CO2 emissions of 403 US hyperscale data centers",
        "operating between May 2024 and April 2025. This page first checks that this tool reproduces their CO2 result, and then adds two things their study does not contain:",
        "the fine-particle (PM2.5) pollution and deaths from the same electricity, and the water used by the power plants."),
      tags$table(class = "table table-sm", style = "max-width: 900px",
        tags$thead(tags$tr(tags$th("Step"), tags$th("Their study"), tags$th("This tool"))),
        tags$tbody(
          tags$tr(tags$td("Which data centers"), tags$td("403 hyperscale facilities, May 2024 to April 2025. The facility list is not public (data-use agreement)"),
                  tags$td("The same electricity, from their public totals for 23 balancing authorities. Their method spreads each facility's use over its whole balancing authority, so the totals are enough; no site locations are used")),
          tags$tr(tags$td("1. Electricity each facility uses"), tags$td("Facility capacity x 8,760 h x a load coefficient (0.48 to 0.70; central 0.58)"), tags$td("Taken from their published totals by balancing authority")),
          tags$tr(tags$td("2. Which plants supply it"), tags$td("Every plant in the facility's balancing authority, in proportion to its generation (EPA eGRID2023)"), tags$td("Same rule, rebuilt from eGRID2023 plant records")),
          tags$tr(tags$td("3. CO2"), tags$td("Yes"), tags$td(strong("Reproduced"), " (compared below)")),
          tags$tr(class = "table-success", tags$td("4. SO2, NOx and PM2.5 from those plants"), tags$td("No"), tags$td(strong("Added here"))),
          tags$tr(class = "table-success", tags$td("5. PM2.5 downwind and who is exposed"), tags$td("No"), tags$td(HTML("<strong>Added here</strong>: InMAP Source-Receptor Matrix"))),
          tags$tr(class = "table-success", tags$td("6. Deaths attributable to that PM2.5"), tags$td("No"), tags$td(strong("Added here"))),
          tags$tr(class = "table-success", tags$td("7. Water used by the power plants"), tags$td("No"), tags$td(HTML("<strong>Added here</strong>: EIA plant cooling data")))))),
    layout_columns(fill = FALSE, col_widths = c(4, 8),
      selectInput("hv_u", "Their facility-load scenario", selected = "central",
                  choices = setNames(names(hv$u), sprintf("%s (u = %s)", c(low = "Low", central = "Central", continuity = "Intermediate-high", ai_high = "AI-weighted high")[names(hv$u)], hv$u))),
      div(class = "small text-muted pt-4", "Only the central scenario is public by balancing authority; the others are scaled in proportion, as in their own totals.")),
    h5("Reproduced"),
    layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
      value_box("Electricity (theirs)", textOutput("hv_twh"), "403 facilities in 23 balancing authorities", theme = "primary"),
      value_box("CO2, their result", textOutput("hv_co2_theirs"), "from their public repository", theme = "secondary"),
      value_box("CO2, this tool", textOutput("hv_co2_ours"), textOutput("hv_co2_diff"), theme = "secondary")),
    h5("Added here"),
    layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
      value_box("PM2.5 deaths per year", textOutput("hv_deaths"), textOutput("hv_deaths_sub"), theme = "danger"),
      value_box("Power-plant water consumed", textOutput("hv_water"), textOutput("hv_water_sub"), theme = "info"),
      value_box("Plant emissions per year", textOutput("hv_em"), "SO2, NOx and primary PM2.5 from the attributed generation", theme = "light")),
    layout_columns(col_widths = c(7, 5),
      card(card_header("PM2.5 from the fleet's electricity, by county (annual mean, ng/m3)"), leafletOutput("hv_map", height = 430)),
      card(card_header("Where the electricity is used, and where the deaths fall"), plotOutput("hv_state_plot", height = 430, fill = FALSE))),
    table_card("By balancing authority: their CO2, this tool's CO2, and the additions", DTOutput("hv_ba_tab")),
    layout_columns(col_widths = c(7, 5),
      table_card("By state", DTOutput("hv_state_tab")),
      card(card_header("Exposure by race and ethnicity"), plotOutput("hv_grp_plot", height = 260, fill = FALSE),
           helpText("Population-weighted PM2.5 from the fleet, relative to the average for everyone. Populations are the model's own, from about 2010."))),
    div(class = "small text-muted", style = "max-width: 1000px",
      p(strong("How to read this. "), "The additions keep their method exactly: average mix by balancing authority, and no adjustment for transmission losses (adding 4.2% would raise every figure by 4.4%).",
        "A 'plants that respond to new load' view would give higher numbers. Two hydro utility districts carry no emissions under this method.",
        "On-site cooling water is not included because facility-level data are not public. Deaths use the Krewski function; the Lepeule function gives about 2.2 times as many."),
      p(sprintf("Their totals: github.com/gianguidi/hyperscale-emissions, public/data_BA_level.csv (commit %s). Built %s. Full tables are in analysis/output/.",
                substr(as.character(hv$source), 1, 7), hv$built))))
}

# A card for a data table: sized to its content (not stretched to fill the page), so notes below the table
# never overlap its rows.
table_card <- function(title, ...) card(fill = FALSE, card_header(title), card_body(fillable = FALSE, ...))

ch_ui <- function() {
  if (is.null(ch)) return(card(card_header("Not built yet"), p("Run Rscript analysis/09_chen2026_comparison.R (see README.md), then restart the app.")))
  tagList(
    div(style = "max-width: 1000px",
      h4("Chen et al. (2026): the same demand, through this tool"),
      p("Chen, Selin and colleagues (Environmental Research Letters, 2026) estimated the air pollution and deaths caused by the electricity US data centers drew",
        "from the grid in 2023: 513 deaths a year from PM2.5 and 137 from ozone. They used an hourly model of which power plants run, a full atmospheric chemistry",
        "model and the GEMM health response. This page runs their state-by-state demand through this tool and compares the results step by step."),
      tags$table(class = "table table-sm", style = "max-width: 900px",
        tags$thead(tags$tr(tags$th("Step"), tags$th("Their study"), tags$th("This tool"))),
        tags$tbody(
          tags$tr(tags$td("Which data centers"), tags$td("All US data centers, as a share of each state's 2023 electricity use (EPRI); no facility list. Not the same set as Guidi et al., who cover hyperscale sites only"),
                  tags$td("The same state totals. Each state's load is split over its grid regions by population, since no site locations are given")),
          tags$tr(tags$td("1. Data center demand by state"), tags$td("EPRI state shares for 2023: 152.3 TWh, 171 TWh of generation"), tags$td(HTML("<strong>Same</strong> (their Table S1), grossed up to the same generation"))),
          tags$tr(tags$td("2. Which plants supply it"), tags$td("Hourly least-cost dispatch of every generator across 64 power regions, with trade between them"),
                  tags$td("eGRID2023 mix of the state's subregion: average of all plants, or the plants that respond to new load (non-baseload)")),
          tags$tr(tags$td("3. Air pollution"), tags$td("GEOS-Chem full chemistry for 2023, about 50 km"), tags$td("InMAP Source-Receptor Matrix (2005 chemistry), 1 to 48 km")),
          tags$tr(tags$td("4. Pollutants counted"), tags$td("PM2.5 and ozone"), tags$td("PM2.5 only")),
          tags$tr(tags$td("5. Health response"), tags$td("GEMM (Burnett et al. 2018)"), tags$td("Krewski, GEMM slope or Lepeule (choose below)")),
          tags$tr(class = "table-success", tags$td("6. Backup diesel generators"), tags$td("Not included"), tags$td(HTML("<strong>Virginia data centers page</strong>: from the air permits")))))),
    layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
      selectInput("ch_mix", "This tool's plants", c("Plants that respond to new load (non-baseload)" = "nb", "Average of all plants" = "avg")),
      selectInput("ch_crf", "This tool's health response", setNames(names(CRF), vapply(CRF, `[[`, "", "label")), selected = "gemm"),
      div(class = "small text-muted pt-4", "Deaths scale with the health response's slope, so these are the same runs rescaled.")),
    layout_columns(fill = FALSE, col_widths = breakpoints(sm = c(6, 6, 6, 6), xxl = c(3, 3, 3, 3)),
      value_box("Demand and generation", sprintf("%s TWh", fmt(sum(ch$states$dc_twh), 1)), sprintf("%s TWh generated, in both", fmt(ch$chen$gen_twh)), theme = "primary"),
      value_box("NOx from the power plants", textOutput("ch_nox"), textOutput("ch_nox_sub"), theme = "secondary"),
      value_box("PM2.5 deaths per year", textOutput("ch_deaths"), textOutput("ch_deaths_sub"), theme = "danger"),
      value_box("Where the deaths fall", textOutput("ch_cor"), "correlation of each state's share of deaths, theirs vs this tool", theme = "info")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Share of deaths in each state: their study vs this tool"), plotOutput("ch_plot", height = 460, fill = FALSE),
           helpText("Circle size: the state's data center load. On the dashed line the two agree. Their shares include ozone deaths (about a fifth).")),
      card(card_header("Totals, step by step"), tableOutput("ch_tab"),
           h6("What differs, and why"),
           tags$ul(class = "small",
             tags$li(strong("Health response. "), "Most of the gap in deaths. GEMM is steeper than Krewski at US pollution levels; with the GEMM option the gap closes from about 1.8 times to 1.2 times."),
             tags$li(strong("The Midwest. "), "They put a larger share of deaths in the Midwest (15% against 10%). Their supplement finds the InMAP matrix understates nitrate formed from NOx there, because its chemistry predates today's ammonia-rich air."),
             tags$li(strong("New York and North Carolina. "), "This tool puts more deaths there. Each state's load is split over its grid regions by population here, which sends New York's into New York City's dense, high-impact region."),
             tags$li(strong("Virginia. "), "Both put only 4 to 5% of the deaths in Virginia, though it uses 22% of the electricity: the generation and the pollution are elsewhere."),
             tags$li(strong("Ozone. "), "Not modelled here; it adds about a quarter to their PM2.5 deaths.")))),
    table_card("By state", DTOutput("ch_state_tab")),
    div(class = "small text-muted", style = "max-width: 1000px",
      p(strong("Source. "), "Chen Y, Wang S, Senga JRL, White AS, Wong AYH, Freese LM, Bell ML, Selin NE (2026). Spatially distributed air quality and health impacts",
        "of data center electricity demand in the United States. Environ. Res. Lett. 21 214046, ",
        tags$a("doi:10.1088/1748-9326/aebbd4", href = "https://doi.org/10.1088/1748-9326/aebbd4", target = "_blank"),
        " (CC BY 4.0). Demand and deaths by state are their Supporting Information Table S1; their full results are due on Zenodo after an embargo.",
        " Code: ", tags$a("analysis/09_chen2026_comparison.R", href = paste0(REPO, "analysis/09_chen2026_comparison.R"), target = "_blank"), ". Built ", ch$built, ".")))
}

SES_NOTE <- paste("Population groups: American Community Survey 2019-2023 (5-year), at the census block group (2023 boundaries).",
                  "Income fifths rank every US block group by median household income, each fifth holding a fifth of the US population,",
                  "so Virginia, a high-income state, has fewer than a fifth of its people in the lowest fifth.")
va_ui <- function() {
  if (is.null(va)) return(card(card_header("Not built yet"), p("Run analysis/05_va_permits.R and then analysis/06_va_noise.R (see 'Virginia data center air permits' in README.md), then restart the app.")))
  S <- va$sites; num <- function(x) suppressWarnings(as.numeric(x))
  gw <- sum(num(S$total_ekw), na.rm = TRUE) / 1e6; g <- S[is.finite(num(S$deaths_grid)), ]
  rr <- va$reported_ratio; rep_nox <- if (!is.null(rr)) rr$share_of_permitted[rr$pollutant == "nox"] else NA
  rp <- va$reported; rep_t <- if (!is.null(rp)) rp$reported_tons[rp$scope == "county" & rp$pollutant == "nox"] else NA
  tagList(
    div(style = "max-width: 1000px",
      h4("Virginia data centers: what their air permits allow"),
      p("Most data centers in Virginia hold an air permit from the state Department of Environmental Quality (DEQ) for their backup diesel generators.",
        sprintf("DEQ lists %d; %d are current here (%d were read; replaced permits are dropped; one is not available, see the notes).", va$n_list, nrow(S), va$n_list - 1L),
        "Each permit gives the engines, their ratings, annual emission limits and operating terms. This page shows what the permits add up to,",
        "how that compares with what the sites reported emitting, and the deaths from the fine particles (PM2.5) the emissions form.")),
    layout_columns(fill = FALSE, col_widths = breakpoints(sm = c(6, 6, 6, 6), xxl = c(3, 3, 3, 3)),
      value_box("Current permits", nrow(S), sprintf("%s engines, %.1f GW of backup generators", fmt(sum(num(S$engines), na.rm = TRUE)), gw), theme = "primary"),
      value_box("Permitted NOx", sprintf("%s t/yr", fmt(sum(num(S$nox_tpy), na.rm = TRUE) * 0.90718474)), "if every site emitted its annual limit (metric tonnes)", theme = "secondary"),
      value_box("Reported in 2025", if (is.finite(rep_nox)) sprintf("%.0f%%", 100 * rep_nox) else "-",
                if (is.finite(rep_nox)) sprintf("of the permitted NOx: Loudoun County's data centers reported %s tons to DEQ", fmt(rep_t)) else "add deq_reported.csv and rerun analysis/05", theme = "info"),
      value_box("PM2.5 deaths per year", sprintf("%s to %s", sig(sum(num(S$deaths_rep), na.rm = TRUE), 2), sig(sum(num(S$deaths_max), na.rm = TRUE), 2)),
                "from the reported level to every permit at its limit", theme = "danger")),
    layout_columns(col_widths = breakpoints(sm = c(12, 12), xl = c(7, 5)),
      card(card_header("Where the permitted sites are"),
        layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
          selectInput("va_col", "Colour sites by", c("Permitted NOx (tons/yr)" = "nox", "Deaths/yr at the permitted maximum" = "deaths", "Generator capacity (MW)" = "mw")),
          selectInput("va_ring", "Noise rings (screening estimate)", c("None" = "none", "Generator test, one engine" = "test", "Outage: every generator" = "outage", "Cooling equipment" = "cool"), selected = "none"),
          radioButtons("va_case", "Noise assumption", c("Quieter" = "quiet", "Central" = "central", "Louder" = "loud"), selected = "central", inline = TRUE)),
        radioButtons("va_view", NULL, c("Northern Virginia" = "nova", "All of Virginia" = "all"), inline = TRUE),
        leafletOutput("va_map", height = 560),
        helpText("Circle size: generator capacity. Hollow circles are permits placed at their county's centre because the site could not be located;",
                 "they have no noise rings. Rings (55 dB(A) inner, 45 dB(A) outer) are drawn downwind with no barriers; see the noise section below.")),
      card(card_header("Air pollution: four cases, deaths under three assumptions"), tableOutput("va_cases"),
           helpText("The last three columns are deaths a year from the PM2.5 these emissions form (InMAP).",
                    "Reported level: every permit at the share of its limits that Loudoun County's data centers reported using in 2025.",
                    "Routine testing: each engine's permitted testing hours (32 h where none is stated) at 75% load, at EPA Tier 2 rates.",
                    "Grid support adds 50 h per engine in grid emergencies, crediting SCR.",
                    "Krewski: 6% more deaths per 10 ug/m3. Orellano (2024 WHO meta-analysis): 9.5%.",
                    "2012 chemistry: the model's air chemistry is that of 2005; with the cleaner air of 2012 a tonne of NOx forms 29% less particulate (Holt et al. 2015)."),
           card_header("Operating terms in the permits"), tableOutput("va_terms"))),
    layout_columns(col_widths = breakpoints(sm = c(12, 12, 12), xl = c(4, 3, 5)),
      table_card("Permitted, estimated and reported", tableOutput("va_reported"),
           helpText("Reported: DEQ's draft 2025 inventory of data center emissions in Loudoun County, and DEQ's assessment of one site (Vantage VA2, whose gas turbines run as primary power).",
                    "The inventory covers sites running in 2025; the permits include sites still being built, so a running site uses a larger share of its limit than the county figure.",
                    "The routine-testing estimate is about three times what was reported: it assumes every permitted engine is installed and run for all its permitted testing hours at 75% load.")),
      table_card("How well the permits were read, and where sites are", tableOutput("va_checks"),
           helpText("The check was a second reading by the same analyst, with the PDF open, of permits drawn at random; testing hours were not checked.",
                    "Every miss read too few engines; the misses found were corrected by hand. Site points: see Methods for each source.")),
      table_card("Who is exposed to the PM2.5", tableOutput("va_who"), uiOutput("va_who_note"))),
    if (!is.null(va$aermod)) layout_columns(col_widths = c(7, 5),
      card(card_header("Next to the sites: near-field model (AERMOD)"),
           layout_columns(fill = FALSE, col_widths = c(7, 5),
             selectInput("va_aer_run", "Case", setNames(va$aermod_runs$run, sprintf("%s: %s%s", substr(va$aermod_runs$site, 1, 40), va$aermod_runs$case,
                                                                              ifelse(va$aermod_runs$pick == "one engine", sprintf(", stack %g m", va$aermod_runs$stack_m), "")))),
             radioButtons("va_aer_stat", "Ring value", c("Highest point" = "max", "Average round the ring" = "mean"), inline = TRUE)),
           plotOutput("va_aer_plot", height = 330, fill = FALSE)),
      table_card("What the near-field runs assume", tableOutput("va_aer_tab"),
           helpText("The regional model's grid cells are a kilometre or more across; this is EPA's model for the first few kilometres.",
                    "The permits give no stack heights, exhaust data or building layouts, so stacks are assumed and building downwash is left out, which understates levels close to a site.",
                    "No background is added. An outage is a few hours in a year: the 1-hour values show what the weather could give, not what is expected in a year.",
                    "Weather is Washington Dulles, built from NOAA's hourly observations without 1-minute winds, so calm hours, which the model skips, are more frequent than in a regulatory data set.",
                    tags$a("analysis/10_va_aermod.R", href = paste0(REPO, "analysis/10_va_aermod.R"), target = "_blank")))),
    table_card("Every current permit", DTOutput("va_tab")),
    div(style = "max-width: 1000px; margin-top: 1.5rem",
      h5("Noise: a screening estimate"),
      p(class = "small text-muted", "A secondary result. The permits say nothing about noise, so engine loudness comes from makers' published levels, the enclosure fitted is unknown,",
        "and cooling equipment is estimated from generator capacity. Levels are A-weighted, which understates the low-frequency hum residents report most. Not a noise study.",
        "Every assumption, its effect and its source: ", tags$a("analysis/06_va_noise_assumptions.md", href = paste0(REPO, "analysis/06_va_noise_assumptions.md"), target = "_blank"), ".")),
    layout_columns(col_widths = c(7, 5),
      table_card("People inside each noise level", tableOutput("va_noise_people"),
           helpText("People living where the level is at or above the threshold, with every site's cooling (or every site's generators in an outage) added together;",
                    "a test is one engine at one site at a time. Located sites only, so the counts are low.",
                    "Quieter, central and louder are the enclosure (Level 2, Level 1, none) or the chillers (extra-low-noise, low-noise, standard).",
                    if (!is.null(va$noise_headline)) paste0("Ground and terrain: ", tolower(va$noise_headline), ", within 5 km of each site; no buildings or walls.")),
           if (!is.null(va$noise_methods)) tagList(h6(class = "mt-3", "How much the ground and terrain choice matters"), tableOutput("va_noise_methods"),
             helpText("People inside each level in the central case, under four choices. Hard ground reflects sound and absorbs none, the cautious choice. Terrain is read from elevation data (about 30 m) and counts where a rise stands more than 3 m above the line of sight.",
                      "The land-cover map (USGS NLCD 2021) sets how much of the ground counts as soft in each direction. The same options are on the Noise (experimental) page.",
                      "The last two rows use building footprints: people placed at buildings, and rows of buildings allowed to screen sound (ISO 9613-2 Annex A, up to 10 dB), which is not a cautious assumption."))),
      table_card("Who lives within 45 dB(A) of cooling", tableOutput("va_noise_who"), uiOutput("va_noise_who_note"))),
    div(class = "small text-muted", style = "max-width: 1000px",
      p(strong("Notes. "), "Permits were saved by hand from DEQ's list (DEQ refuses scripted downloads) and read by scripts/08; values that could not be read reliably were read by hand.",
        "Not available: ", va$missing, ". Built ", va$built, ".")))
}

# ---- Noise (experimental): the Virginia screening calculation for any equipment the user enters ----
# ---- Start here: the tool in plain language ---------------------------------------------------------------
st_ui <- function() {
  ask <- function(q, a, id, btn) card(fill = FALSE, card_body(fillable = FALSE, h5(q), p(class = "text-muted", a),
                                                            actionButton(id, btn, class = "btn-primary btn-sm")))
  div(class = "container", style = "max-width: 1100px;",
    p(class = "text-uppercase text-muted small mt-3 mb-0", "Community Impact Check: data centers and other large electricity users"),
    h2(class = "mt-1", "What does a large new electricity user do to the air, the water and the people next door?"),
    p(class = "lead", "A data center, a factory or a charging depot can draw power around the clock. Somewhere, power plants burn more fuel to supply it,",
      "its backup engines are tested through the year, and its cooling runs day and night. This tool puts numbers on those effects for any place in the contiguous United States, using public data only."),
    p("It is written for the people who live with these decisions: residents, community groups, and local planners and officials weighing a proposal. It needs only the few facts a public notice or application usually gives, and it does not rely on the project appearing in anyone's list."),
    uiOutput("st_example"),
    h4(class = "mt-4", "Start from your question"),
    layout_columns(col_widths = c(6, 6), fill = FALSE,
      ask("A data center has been proposed near us. What would it do?", "Enter where it would be and how large, from the application or the public notice. See the carbon dioxide, the air pollution and the deaths it is expected to cause, the water used, and who would breathe the pollution. It works for projects that no list has picked up yet.", "st_go_explore", "Assess a proposal"),
      ask("What do the data centers already there add up to?", "Switch between published lists of facilities: Virginia's permitted data centers, 403 hyperscale sites, and four open inventories. Each is run through the same calculation.", "st_go_va", "Existing facilities")),
    layout_columns(col_widths = c(6, 6), fill = FALSE,
      ask("How loud would it be for the neighbours?", "Experimental. For a proposed site or an existing Virginia facility: how far the sound of generators and cooling carries, how many people live inside that distance, and what terrain or a wall does.", "st_go_noise", "Noise (experimental)"),
      ask("How is each number worked out, and does it agree with published studies?", "Every method, data source and known weakness, with links to the code, and the tool run against two 2026 papers.", "st_go_methods", "Methods and comparisons")),
    h4(class = "mt-4", "How to read the numbers"),
    tags$dl(
      tags$dt("Carbon dioxide"), tags$dd("Tonnes a year from the power plants that supply the load, and from engines on the site. The answer depends on which plants you assume respond to the new demand, so the tool shows more than one assumption."),
      tags$dt("Deaths from fine particles (PM2.5)"), tags$dd("Power plants and diesel engines release gases and soot that become fine particles, and long-term exposure to these shortens lives.",
        "The figure is a statistical expectation across everyone downwind, often hundreds of kilometres away. It does not point to particular people.",
        "It changes by a factor of two to three depending on which health study is used, and you can switch between studies."),
      tags$dt("Water"), tags$dd("Water evaporated for cooling at the site, and water consumed at the power plants. Consumed means it does not return to the river or aquifer it came from."),
      tags$dt("Noise"), tags$dd("Sound levels in A-weighted decibels, dB(A), at a distance from the equipment. The tool reports two levels: 55 dB(A), Loudoun County's limit at homes, and 45 dB(A), about 10 dB above a quiet suburban night. These are screening estimates on flat, open ground."),
      tags$dt("Who is exposed"), tags$dd("For each group of people, the average pollution they receive divided by the average for everyone. 1 means the same as everyone; 2 means twice as much. Groups come from the American Community Survey 2019–2023 at the census block group.")),
    h4(class = "mt-4", "What this tool cannot tell you"),
    tags$ul(
      tags$li("Whether a particular project meets the law. That takes the permit application's own modelling, with the real stacks, buildings, terrain and weather."),
      tags$li("What happens hour by hour. Results are annual averages, and the grid figures describe the power system of the data year, not the plants that will be built or retired later."),
      tags$li("Effects it does not model: ozone, pollution within a few hundred metres of the engines (except the Virginia near-site runs), electricity bills, land, jobs, and the making of the equipment."),
      tags$li("An exact answer. The air model is a reduced one built for speed, its chemistry describes 2005 conditions, and the population in its grid dates from about 2010 (the Explore page also gives deaths with 2019\u20132023 population). The Methods page lists the known weaknesses.")),
    h4(class = "mt-4", "Where the numbers come from"),
    p("Power plants and their emissions: EPA eGRID2023. Air pollution and health: the InMAP Source-Receptor Matrix, a published reduced model of how emissions become fine particles across the United States.",
      "Population groups: American Community Survey 2019–2023. Virginia permits: documents of the Virginia Department of Environmental Quality. Noise: the ISO 9613-2 method with published equipment sound levels.",
      "All code is open at ", a(href = "https://github.com/pdez90/us-load-impacts", target = "_blank", "github.com/pdez90/us-load-impacts"), "."),
    p(class = "text-muted small mb-5", "This is a research tool. It is not a regulatory analysis or a noise study, and it has not yet been peer reviewed."))
}


# ---- Existing facilities: one page, several published lists ----------------------------------------------
EX_SETS <- c(if (!is.null(va)) c("Virginia permitted data centers (state air permits)" = "va"),
             if (!is.null(hv)) c("403 hyperscale data centers (Guidi et al. 2026; totals by balancing authority)" = "hv"),
             if (!is.null(fx)) setNames(names(fx$licence), paste(names(fx$licence), "(open inventory)")))
ex_ui <- function() {
  tagList(
    card(fill = FALSE, card_body(fillable = FALSE,
      layout_columns(col_widths = c(5, 7), fill = FALSE,
        selectInput("ex_ds", "Which list of facilities", EX_SETS, selectize = FALSE, width = "100%"),
        div(class = "small text-muted pt-2", "Each list was compiled by someone else, for its own purpose, and they do not agree on which facilities exist or how large they are.",
            "The lists differ in what they record, so the results differ in kind: the Virginia permits give backup generators, the others give capacity from which electricity use is estimated.")))),
    if (!is.null(va)) conditionalPanel("input.ex_ds == 'va'", va_ui()),
    if (!is.null(hv)) conditionalPanel("input.ex_ds == 'hv'", hv_ui()),
    if (!is.null(fx)) conditionalPanel("input.ex_ds != 'va' && input.ex_ds != 'hv'", fx_ui()))
}
fx_ui <- function() {
  tagList(
    div(style = "max-width: 1000px", h4(textOutput("fx_title", inline = TRUE)), uiOutput("fx_intro")),
    layout_columns(col_widths = c(5, 7), fill = FALSE,
      checkboxGroupInput("fx_status", "Status", c("Operating" = "operating", "Partly built" = "partly built", "Announced or under construction" = "pipeline"), selected = "operating", inline = TRUE),
      radioButtons("fx_mix", "Electricity comes from", c("The plants that respond to new load" = "nb", "The average of all plants in the region" = "avg"), inline = TRUE)),
    layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
      value_box("Facilities", textOutput("fx_n"), textOutput("fx_n_sub"), theme = "primary"),
      value_box("Carbon dioxide", textOutput("fx_co2"), textOutput("fx_twh"), theme = "secondary"),
      value_box("PM2.5 deaths", textOutput("fx_deaths"), "a year, Krewski et al. response", theme = "danger"),
      value_box("Power-plant water consumed", textOutput("fx_water"), "on-site cooling water is not included", theme = "info")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Where they are"), leafletOutput("fx_map", height = 480), helpText("Circle area follows capacity. Grey circles have no capacity recorded and are not in the totals.")),
      table_card("Every facility in the list", DTOutput("fx_tab"),
        layout_columns(col_widths = c(8, 4), fill = FALSE, helpText("Click a row, then the button, to study that facility's location with every setting open."),
                       actionButton("fx_open", "Assess this location", class = "btn-outline-primary btn-sm")))),
    uiOutput("fx_note"))
}

ns_ui <- function() {
  f <- function(x) HTML(x)
  layout_sidebar(fillable = FALSE,
    sidebar = sidebar(width = 360, open = "always", title = "Noise (experimental)",
      div(class = "alert alert-warning py-2 small", strong("Experimental. "), "A screening estimate, not a noise study. It follows ISO 9613-2:1996, with the departures listed in the table of assumptions."),
      radioButtons("ns_mode", "Which site", c("A proposed site: I enter the equipment" = "planned", if (!is.null(va)) c("An existing Virginia facility: from its air permit" = "existing")), selected = "planned"),
      conditionalPanel("input.ns_mode == 'existing'", selectizeInput("ns_va", NULL, choices = NULL, options = list(placeholder = "Type a facility or county")),
        helpText("Fills in the site, the number and rating of engines from the permit, and cooling as generator capacity / 1.25. Everything stays editable. The permits say nothing about enclosures or chillers.")),
      conditionalPanel("input.ns_mode == 'planned'", helpText("Click the map to move the site.")),
      layout_columns(col_widths = c(6, 6), numericInput("ns_lat", "Latitude", 38.4994, step = 0.001), numericInput("ns_lon", "Longitude", -77.9691, step = 0.001)),
      h6("Backup generators"),
      layout_columns(col_widths = c(6, 6), numericInput("ns_n", "Number of engines", 40, min = 0, step = 1), numericInput("ns_kw", "Rating of each (kW)", 2500, min = 0, step = 100)),
      numericInput("ns_at_once", "Engines running in a routine test", 1, min = 1, step = 1),
      selectInput("ns_enc", "Enclosure", c(setNames(names(NOISE_GEN), sprintf("%s: %g dB(A) at 7 m", vapply(NOISE_GEN, `[[`, "", "label"), vapply(NOISE_GEN, `[[`, 0, "lp7"))), "My own figure" = "custom"), selected = "central"),
      conditionalPanel("input.ns_enc == 'custom'", numericInput("ns_lp7", "Level at 7 m for a 2,500 kW set, dB(A)", 79, step = 1)),
      h6("Cooling equipment"),
      numericInput("ns_heat", "Heat rejected (MW)", 80, min = 0, step = 5),
      helpText("For an air-cooled data center this is about the IT load. The Virginia page uses generator capacity / 1.25."),
      selectInput("ns_chl", "Chillers", c(setNames(names(NOISE_COOL), sprintf("%s: %g dB(A) sound power per MW", vapply(NOISE_COOL, `[[`, "", "label"), vapply(NOISE_COOL, `[[`, 0, "lw_mw"))), "My own figure" = "custom"), selected = "central"),
      conditionalPanel("input.ns_chl == 'custom'", numericInput("ns_lwmw", "Sound power per MW of heat, dB(A)", 95, step = 1)),
      h6("Levels and site"),
      layout_columns(col_widths = c(6, 6), numericInput("ns_t1", "Higher level, dB(A)", 55, step = 1), numericInput("ns_t2", "Lower level, dB(A)", 45, step = 1)),
      radioButtons("ns_ground", "Ground between the site and the listener", c("Hard: pavement, water, ice, packed soil (cautious)" = "hard", "Part hard, part soft" = "mixed", "From the land-cover map, by direction" = "map", "Soft: grass, fields, woods (simplified method)" = "soft"), selected = "hard"),
      conditionalPanel("input.ns_ground == 'map'", helpText("Reads the USGS land-cover map (NLCD 2021, 30 m) within 5 km. Woods, fields and grass count as soft; water, built-up land and bare rock as hard; lawns in developed areas as half. If the map server does not answer, the ground is taken as hard.")),
      conditionalPanel("input.ns_ground == 'mixed'", sliderInput("ns_G", "Share of the path that is soft ground (%)", min = 0, max = 100, value = 50, step = 5)),
      helpText("Hard ground reflects sound and absorbs none, so it gives the highest levels. Use it unless you know the path is vegetated."),
      h6("Assumptions you can switch"),
      checkboxInput("ns_terrain", "Use terrain: hills and ridges within 5 km, from elevation data", TRUE),
      conditionalPanel("input.ns_terrain", numericInput("ns_tmargin", "Allowance for elevation error (m)", 3, min = 0, max = 20, step = 1),
        helpText("Terrain counts only where it stands more than this far above the straight line from the equipment to the listener. A larger figure is more cautious. If the elevation server does not answer, the ground is taken as flat.")),
      checkboxInput("ns_refl", "A building wall stands close behind the equipment (+3 dB)", FALSE),
      numericInput("ns_tone", "Penalty for tones or hum, dB", 0, min = 0, max = 10, step = 1),
      helpText("Added to every level, as some noise rules do when the sound has a clear tone or a low-frequency hum. 0 reports the level as it would be measured."),
      sliderInput("ns_units", "Cooling units running (%)", min = 10, max = 100, value = 100, step = 5),
      sliderInput("ns_fan", "Cooling fan speed (% of full)", min = 40, max = 100, value = 100, step = 5),
      helpText("100 and 100 is every unit at full speed, the loudest case. Fewer units change the level by 10 log10(share); slower fans by 50 log10(speed), the usual fan law, which holds only where fans and not compressors set the level."),
      numericInput("ns_bar", "Loss from walls or buildings (dB)", 0, min = 0, max = 30, step = 1),
      helpText("0 means open ground. Walls and buildings in the way commonly cut 5 to 15 dB. Applied to every source."),
      layout_columns(col_widths = c(4, 4, 4), numericInput("ns_hg", "Engine height (m)", NOISE_H[["gen"]], min = 0, step = 1), numericInput("ns_hc", "Cooling height (m)", NOISE_H[["cool"]], min = 0, step = 1),
                     numericInput("ns_hr", "Listener (m)", NOISE_H[["rec"]], min = 0, step = 0.5))),
    div(style = "max-width: 1000px",
      h4("How far could noise from a site reach?"),
      p("Enter the backup generators and cooling load of a site. The page estimates the sound level at any distance from three sources: one or more engines under test,",
        "every engine running in an outage, and the cooling equipment, which runs all the time. It is the calculation used for the permitted sites on the Virginia page.")),
    uiOutput("ns_boxes"),
    layout_columns(col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      card(card_header("Where the levels reach"),
           selectInput("ns_src", "Source shown", c("Cooling equipment" = "3", "Generator test" = "1", "Outage: every generator" = "2", "Outage and cooling together" = "4")),
           leafletOutput("ns_map", height = 430), uiOutput("ns_terrain_note"),
           helpText("Inner ring: the higher level. Outer ring: the lower level. On flat ground the rings are circles, because the method assumes sound travels equally in every direction, downwind. With terrain or the land-cover map, each shape is drawn out to the farthest point in each of 36 directions at which the level is still reached. The table of assumptions is below.")),
      card(card_header("Sound level by distance"), plotOutput("ns_plot", height = 430, fill = FALSE),
           helpText("A-weighted level at the listener's height. Dashed lines are the two levels chosen. Lines are for flat ground with one ground type. With terrain or the land-cover map, the shaded band shows the range over the 36 directions for the source chosen on the map. Within about 150 m of a large site the estimate is too high, because the equipment is spread over the campus and not at one point."))),
    table_card("What is assumed, and which way each assumption leans",
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(style = "width:42%", "Assumption"), tags$th("Effect on the result"))),
        tags$tbody(
          tags$tr(tags$td(strong("Ground: "), "hard by default. You can choose soft, a share of each, or the USGS land-cover map read direction by direction."), tags$td("Cautious. Hard ground gives the highest level the standard allows over flat ground, about 2 to 8 dB above soft ground, which roughly doubles the distances.")),
          tags$tr(tags$td(strong("Terrain: "), "read from elevation data within 5 km (about 30 m resolution, bare earth) when the box is ticked; flat otherwise and beyond 5 km."), tags$td("Ridges and hills that break the line of sight lower the level, by the barrier formula of ISO 9613-2 applied to the single highest obstruction, up to 20 dB. Cautious choices: terrain must clear the line of sight by the allowance entered, only one obstruction counts, and each shape runs to the farthest point reached, so quiet pockets behind a ridge are still inside it. Not covered: slopes that reflect sound back, and sound channelled along valleys.")),
          tags$tr(tags$td(strong("Standard: "), "ISO 9613-2:1996 (ground: Table 3 and equation 10; walls and terrain: equations 12 to 18)."), tags$td("Two departures. Behind a wall or ridge the standard drops the ground term altogether; over hard ground that would remove the 3 to 6 dB of ground reflection, and this page keeps it, which is the cautious side. As a simplification, one ground factor is used for the whole path, where the standard allows a different one near the source, in the middle and near the listener. The 2024 edition of the standard changes the wall formula for low walls at long range and is not used here.")),
          tags$tr(tags$td(strong("Buildings and trees: "), "none in the way, unless you enter a loss or a wall."), tags$td("Cautious. The site's own buildings and rows of houses are ignored as screens.")),
          tags$tr(tags$td(strong("Weather: "), "every listener is downwind, or under a mild night-time temperature inversion, all the time."), tags$td("Cautious for the long-term average, since the wind does not blow towards every home at once. Strong inversions, or sound carried over water, can exceed it on some nights.")),
          tags$tr(tags$td(strong("Air: "), "10 \u00b0C and 70% humidity."), tags$td("Close to neutral. Absorption by air changes with temperature and humidity, mostly at high frequencies.")),
          tags$tr(tags$td(strong("Load: "), "engines at full load; all chillers and fans at full speed."), tags$td("Cautious for cooling, which runs below full speed on cool nights.")),
          tags$tr(tags$td(strong("Equipment at one point: "), "all engines and chillers at the centre of the site."), tags$td("Mixed. Too high within about 150 m of the centre; but homes beside one edge of a large campus are nearer to some equipment than the distance from the centre suggests. Measure from the nearest equipment.")),
          tags$tr(tags$td(strong("Reflections from the site's buildings: "), "not included unless you tick the box."), tags$td("Not cautious when off. A wall close behind the equipment can add up to 3 dB towards the other side; the switch adds the full 3 dB.")),
          tags$tr(tags$td(strong("Character of the sound: "), "only the A-weighted total is reported."), tags$td("Not cautious at 0. Tones and low-frequency hum are more disturbing than the dB(A) figure shows. Some noise rules add a penalty for them; enter one to see its effect.")),
          tags$tr(tags$td(strong("Other noise: "), "the site alone, with no traffic or neighbouring sites."), tags$td("Not cautious where several sites stand together. The Virginia page adds neighbouring sites.")),
          if (!is.null(bgp)) tags$tr(tags$td(strong("People: "), "American Community Survey 2019\u20132023, by census block group."), tags$td("Close to neutral. People are spread evenly within each block group, so counts inside small rings are approximate."))
          else tags$tr(tags$td(strong("People: "), "census counts of about 2010 from the air model's grid."), tags$td("Not cautious where homes have been built since.")))),
      helpText("Using measured land cover and elevation takes a full noise study: the general method of ISO 9613-2 in a noise-mapping program, with a terrain model and the real layout. This page is meant to show whether such a study is warranted.")),
    table_card("Summary", tableOutput("ns_tab"),
      helpText("The levels at 100 m, 500 m and 1 km are for flat ground; the distances and people include terrain and the land-cover map when they are switched on.", PEOPLE_NOTE, "The Virginia page uses census block groups and adds neighbouring sites together.")),
    card(card_header("Would a wall help?"),
      p(class = "small text-muted", style = "max-width: 900px", "A wall works by forcing sound to bend over its top. What matters is how much longer that path is than the straight line, so a wall does most when it is tall and close to the equipment (or close to the listener), and nothing once the listener can see over it. Thickness matters only up to the point where less sound comes through the wall than over it."),
      layout_columns(fill = FALSE, col_widths = breakpoints(sm = c(6, 6, 6, 6, 12), xl = c(2, 2, 2, 2, 4)),
        numericInput("ns_w_h", "Wall height (m)", 8, min = 0, step = 0.5), numericInput("ns_w_dg", "Wall to engines (m)", 15, min = 1, step = 1),
        numericInput("ns_w_dc", "Wall to cooling (m)", 30, min = 1, step = 1), numericInput("ns_w_d", "Listener distance (m)", 300, min = 10, step = 10),
        checkboxInput("ns_w_on", "Apply this wall to the boxes, map, chart and summary above", FALSE)),
      layout_columns(col_widths = breakpoints(sm = c(12, 12), xl = c(7, 5)),
        div(tableOutput("ns_w_tab"), uiOutput("ns_w_note")),
        div(plotOutput("ns_w_plot", height = 330, fill = FALSE),
            helpText("Reduction at the listener distance entered, by wall height. Low-frequency hum (63 Hz) is cut much less than the dB(A) figure, which is dominated by mid and high frequencies. No single wall gives more than about 20 dB.")))),
    card(card_header("How this is calculated"), div(style = "max-width: 900px", class = "small",
      p(strong("1. How loud each source is (sound power, L"), tags$sub("W"), strong(").")),
      p("Makers publish the sound pressure level 7 m from a generator set at full load. For a 2,500 kW set the page offers 74 dB(A) with a Level 2 sound-attenuated enclosure and 79 with a Level 1 enclosure (Caterpillar 3516C data sheets), and 97.5 for a set with no enclosure (MTU 20V4000, exhaust noise excluded). That level is turned into sound power, assuming sound spreads over a hemisphere above hard ground, and scaled to the engine's rating:"),
      p(style = "margin-left: 1.5rem", f("L<sub>W</sub> = L<sub>p,7 m</sub> + 20 log<sub>10</sub>(7) + 8 + 10 log<sub>10</sub>(kW / 2,500)")),
      p(f("N engines running together add 10 log<sub>10</sub>(N): two engines add 3 dB, ten add 10 dB, a hundred add 20 dB.")),
      p(f("Cooling: air-cooled chillers are given 92, 95 or 98 dB(A) of sound power per MW of heat rejected (extra-low-noise, low-noise and standard units; Trane RTAF published data), plus 10 log<sub>10</sub>(MW of heat).")),
      p(strong("2. How the sound falls with distance.")),
      p("The A-weighted method of ISO 9613-2:1996, for a point source and a listener downwind over flat ground with nothing in the way. For soft ground:"),
      p(style = "margin-left: 1.5rem", f("L<sub>p</sub>(d) = L<sub>W</sub> + D<sub>&Omega;</sub> &minus; (20 log<sub>10</sub> d + 11) &minus; &alpha; d &minus; A<sub>gr</sub> &minus; A<sub>bar</sub>")),
      tags$ul(
        tags$li(f("<b>20 log<sub>10</sub> d + 11</b>: spreading. Each doubling of distance takes off 6 dB.")),
        tags$li(f("<b>&alpha; d</b>: absorption by air, 1.9 dB per km for generators and 1.0 dB per km for cooling (the values at 500 Hz and 250 Hz, 10 &deg;C, 70% humidity).")),
        tags$li(f("<b>A<sub>gr</sub></b> = max(0, 4.8 &minus; (2 h<sub>m</sub> / d)(17 + 300 / d)): absorption by the ground, where h<sub>m</sub> is the average of the source and listener heights. It is zero close in and approaches 4.8 dB far away.")),
        tags$li(f("<b>D<sub>&Omega;</sub></b> = 10 log<sub>10</sub>(1 + (d&sup2; + (h<sub>s</sub> &minus; h<sub>r</sub>)&sup2;) / (d&sup2; + (h<sub>s</sub> + h<sub>r</sub>)&sup2;)): sound reflected off the ground, close to +3 dB beyond a few tens of metres.")),
        tags$li(f("<b>Hard ground</b> (the default here): the ground absorbs nothing, so A<sub>gr</sub> = 0, and the reflection term becomes 3 + 3q dB, with q = 1 &minus; 30 (h<sub>s</sub> + h<sub>r</sub>) / d beyond that distance and 0 inside it. This is ISO 9613-2's general method with ground factor G = 0, and it is the same in every frequency band. It adds 3 dB near the site and up to 6 dB far away. With a wall, the reflection is kept and nothing is subtracted from the wall's loss.")),
        tags$li(f("<b>Part hard, part soft</b>: the same general method with G set to the soft share. Ground attenuation is worked out in each of eight octave bands (ISO 9613-2, Table 3) and combined using the equipment's published spectrum, so the result depends on the source: low-pitched sound is absorbed least.")),
        tags$li(f("<b>Switches</b>: a wall close behind the equipment adds 3 dB (one reflection of equal strength); the penalty for tones is added as entered; cooling units running change the sound power by 10 log<sub>10</sub>(share), and fan speed by 50 log<sub>10</sub>(speed).")),
        tags$li(f("<b>A<sub>bar</sub></b>: the loss from walls or buildings. Either the figure you enter, or the wall described in the wall section (item 4). The Virginia page uses 0."))),
      p("Sources are added on an energy basis: two sources of equal level give 3 dB more than one, and a source 10 dB below another adds less than half a decibel."),
      p(strong("3. With the numbers entered.")), uiOutput("ns_worked"),
      p(strong("4. Walls.")),
      p(f("The wall calculation is the single-barrier method of ISO 9613-2:1996. Sound that used to travel straight from the source to the listener (distance d) must now go up to the top of the wall and down again (a + b). The extra distance is z = a + b &minus; d. The reduction is")),
      p(style = "margin-left: 1.5rem", f("D<sub>z</sub> = 10 log<sub>10</sub>(3 + 20 z K / &lambda;), limited to 20 dB")),
      p(f("where &lambda; is the wavelength (speed of sound 343 m/s divided by frequency: 0.69 m at 500 Hz, 1.4 m at 250 Hz, 5.4 m at 63 Hz) and K, slightly below 1 at long range, allows for wind bending sound back down over the wall. With z = 0, a wall that only just blocks the view, the reduction is about 5 dB. An extra path of half a metre gives 13 dB at 500 Hz and 7 dB at 63 Hz. If the listener can see over the wall, z counts as negative and the reduction falls quickly to nothing. A wall also removes the ground's own absorption, so the gain used is D<sub>z</sub> &minus; A<sub>gr</sub>, never below zero.")),
      p(f("Because the reduction depends on wavelength, the page works it out separately in eight octave bands (63 Hz to 8 kHz), weights the bands by how much of the equipment's A-weighted sound each carries, and adds them up again. The band shares come from published maker's data: Cummins sound data sheets for diesel sets (an enclosed 500 kW set for the two enclosure levels, an open 2,000 kW set for no enclosure) and Trane air-cooled chiller sound data (standard and low-noise options). They stand for the type of equipment, not the exact model; a measured spectrum for the real units would be better. High frequencies are also absorbed by air on the way, so far from a site what is left is lower-pitched and a wall does less.")),
      p(f("<b>Thickness.</b> Sound also passes through the wall. For a solid panel with no gaps, the loss through it rises with its weight: TL = 20 log<sub>10</sub>(m f) &minus; 47 dB, where m is the weight per square metre (kg/m&sup2;) and f the frequency. The page asks for the weight at which sound through the wall is 10 dB below sound over it, and never less than the 10 kg/m&sup2; that ISO 9613-2 requires. Beyond that weight, more thickness changes nothing; more height does. Gaps under or between panels undo a wall quickly, and the wall must be long enough that sound does not simply go round the ends: a common highway rule (FHWA) is to extend it past the last source by four times the distance between wall and listener, or to wrap it round the equipment.")),
      p(strong("5. What this leaves out.")),
      tags$ul(
        tags$li("Layout: every source is at one point. Real engine yards and rooftops spread over hundreds of metres, and buildings shield some directions."),
        tags$li("Low-frequency sound: A-weighting discounts the hum from fans and engines that neighbours most often report, and that travels furthest."),
        tags$li("Load: published levels are at full load. Routine tests are often run at part load and are a few decibels quieter."),
        tags$li("Weather and terrain: the method is for a light wind towards the listener, which is the louder case. Hills, upwind positions and daytime turbulence lower levels."),
        tags$li("Other sources: transformers, substations, traffic and the background are not included.")),
      p("Levels for comparison: 55 dB(A) is Loudoun County's limit at a residential boundary, and the level the WHO's 1999 community noise guidelines associate with serious annoyance outdoors in daytime; 45 dB(A) is about 10 dB above a quiet suburban night.",
        "Code: ", tags$a("R/calc.R", href = paste0(REPO, "R/calc.R"), target = "_blank"), " (functions starting noise_). Every assumption and its source: ",
        tags$a("analysis/06_va_noise_assumptions.md", href = paste0(REPO, "analysis/06_va_noise_assumptions.md"), target = "_blank"), "."))))
}

ui <- if (is.null(app)) no_data_ui else page_navbar(
  title = "Community Impact Check", window_title = "Community Impact Check: data centers and other large electricity users", fillable = FALSE, id = "nav",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  nav_panel("Start here", st_ui()),
  nav_panel("Assess a proposal", layout_sidebar(fillable = FALSE,
  sidebar = sidebar(
    width = 380, open = "always", title = "Describe the proposal",
    helpText("Enter what is known about the proposal. Everything can be changed and the results update as you type. Where the application is silent, the starting values are typical ones; scroll down for more."),
    tags$details(class = "small mb-2", tags$summary("Where to find these numbers"),
      tags$ul(class = "mt-1",
        tags$li(strong("Capacity (MW): "), "the rezoning or site-plan application, the utility's service request, or the developer's announcement. If only the backup generators are known, their number times their rating is a little above the site's capacity."),
        tags$li(strong("Backup generators: "), "the state air permit application lists how many, how large, and how many hours they may run."),
        tags$li(strong("Cooling and water: "), "the water or sewer service request, or the site plan. If it is not stated, ask: in this tool's starting values, evaporative cooling uses nine times the on-site water of air or closed-loop cooling."),
        tags$li(strong("Electricity: "), "unless the proposal includes its own power plant or a contract for new clean power in every hour, use the first grid option."))),
    if (isTRUE(app$meta$synthetic)) div(class = "alert alert-danger", strong("Synthetic test data."), " None of these numbers are real."),
    h6("1. Where"),
    radioButtons("loc_mode", NULL, c("Choose a county" = "county", "Enter latitude and longitude" = "latlon"), selected = "county"),
    conditionalPanel("input.loc_mode == 'county'",
      selectInput("state", "State", choices = states, selected = default_state),
      selectizeInput("fips", "County (type to search)", choices = counties_in(default_state), selected = default_fips)),
    conditionalPanel("input.loc_mode == 'latlon'",
      layout_columns(col_widths = c(6, 6),
        numericInput("lat", "Latitude", value = round(cty$lat[match(default_fips, cty$fips)], 4), min = 24, max = 50, step = 0.01),
        numericInput("lon", "Longitude", value = round(cty$lon[match(default_fips, cty$fips)], 4), min = -125, max = -66, step = 0.01)),
      uiOutput("latlon_note")),
    uiOutput("region_note"),
    helpText("You can also click the map to set the location."),
    hr(), h6("2. Capacity"),
    numericInput("mw", "Capacity (MW)", value = 300, min = 0, step = 10),
    selectInput("preset", "Type of load", choices = setNames(names(PRESETS), vapply(PRESETS, `[[`, "", "label"))),
    radioButtons("basis", "The MW figure is", c("IT / process load (multiplied by PUE)" = "it", "the whole facility" = "facility"), selected = "it"),
    sliderInput("lf", "Average utilisation (load factor)", min = 0.05, max = 1, value = 0.70, step = 0.05),
    helpText(HTML("The fraction of the capacity shown above (MW) that the site draws on average over a year; 1 means full capacity year-round.",
                  "There is no standard value. Berkeley Lab researchers have used roughly 70% average server utilisation, with an uncertainty",
                  "range of 30&ndash;80%, but server utilisation is not the same as facility power demand. Operators often reserve more capacity",
                  "than they use. Use the facility&rsquo;s measured annual average demand divided by its capacity, if available.")),
    numericInput("pue", "PUE (facility energy / IT energy)", value = 1.2, min = 1, max = 3, step = 0.05),
    numericInput("wue", "On-site water use (L per kWh of IT / process energy)", value = 1.8, min = 0, step = 0.1),
    hr(), h6("3. Where the electricity comes from"),
    radioButtons("scenario", NULL, choices = SCENARIOS, selected = "nb"),
    uiOutput("scenario_help"),
    conditionalPanel("input.scenario == 'custom'", uiOutput("custom_ui")),
    conditionalPanel("input.scenario == 'avg' || input.scenario == 'nb' || input.scenario == 'custom'",
      sliderInput("loss", "Lost in transmission and distribution (%)", min = 0, max = 12, value = 4.2, step = 0.1),
      uiOutput("loss_help"),
      sliderInput("clean", "Share met by new carbon-free supply, hour by hour (%)", min = 0, max = 100, value = 0, step = 5),
      helpText("This is a what-if you set, not data, so it starts at 0. Use it for the share of the load that is covered in every hour",
               "by new carbon-free generation built or contracted for this facility; that share is taken out of the grid supply above.",
               "Annual certificates or contracts that are not matched hour by hour should not be counted here.")),
    conditionalPanel("input.scenario == 'onsite'",
      selectInput("onsite_preset", "Plant type", choices = setNames(names(ONSITE), vapply(ONSITE, `[[`, "", "label")), selected = "sc_scr"),
      layout_columns(col_widths = c(6, 6),
        numericInput("os_co2", "CO2 kg/MWh", 530), numericInput("os_nox", "NOx kg/MWh", 0.04),
        numericInput("os_so2", "SO2 kg/MWh", 0.003), numericInput("os_pm", "PM2.5 kg/MWh", 0.03),
        numericInput("os_water", "Water L/MWh", 0), numericInput("os_h", "Release height m", 60, min = 0)),
      helpText("Illustrative rates: replace them with the permit values. Release height is stack height plus plume rise.")),
    hr(),
    checkboxInput("gs_on", strong("Add backup diesel generators"), FALSE),
    conditionalPanel("input.gs_on",
      selectInput("gs_tier", "Emission standard", choices = setNames(names(GENSETS), vapply(GENSETS, `[[`, "", "label"))),
      layout_columns(col_widths = c(6, 6),
        numericInput("gs_n", "Number of generators", 41, min = 0, step = 1), numericInput("gs_kw", "kW each", 2500, min = 0, step = 100),
        numericInput("gs_hours", "Hours run per year, each", 50, min = 0, step = 10), numericInput("gs_load", "Average load while running (%)", 75, min = 0, max = 100),
        numericInput("gs_h", "Release height m", 10, min = 0)),
      helpText("The count starts at enough 2.5 MW units to carry the facility's full load, plus one spare; change it to the site's actual number. ",
               "Emergency engines may run up to 100 hours a year for testing, maintenance and limited non-emergency use under federal rules ",
               "(40 CFR 60.4211(f)); there is no cap during real outages. Testing often runs at part load. ",
               "Emissions are released at the site, near the ground, and added to whichever supply option is chosen above. ",
               "Rates: EPA limits for engines of 560 kW and over (the whole Tier 2 NMHC+NOx limit is counted as NOx, an upper bound).")),
    hr(),
    accordion(open = FALSE, accordion_panel("Advanced settings",
      selectInput("subrgn", "Grid region", choices = c("Automatic (from the county)" = "", setNames(regions, region_label(regions)))),
      helpText("The region is found automatically from the county. Change it only if you know the site is served from a different region."),
      selectInput("crf", "Health response to PM2.5", choices = setNames(names(CRF), vapply(CRF, `[[`, "", "label"))),
      numericInput("vsl", "Value of a statistical life (million $)", value = 13, min = 0, step = 0.5))),
    downloadButton("dl", "County results (CSV)"),
    if (has_cells) downloadButton("dl_cells", "Grid-cell results (CSV)")
  ),
  layout_columns(fill = FALSE, col_widths = breakpoints(sm = c(6, 6, 6, 6), xxl = c(3, 3, 3, 3)),   # two per row until the window is wide
    value_box("Electricity", textOutput("vb_twh"), textOutput("vb_twh_sub"), theme = "primary"),
    value_box("CO2", textOutput("vb_co2"), textOutput("vb_co2_sub"), theme = "secondary"),
    value_box("PM2.5 deaths", textOutput("vb_deaths"), textOutput("vb_deaths_sub"), theme = "danger"),
    value_box("Water consumed", textOutput("vb_water"), textOutput("vb_water_sub"), theme = "info")),
  navset_card_tab(id = "explore_tabs",
    nav_panel("Map", uiOutput("map_note"),
              layout_columns(fill = FALSE, col_widths = c(8, 4),
                             div(class = "small text-muted", textOutput("map_mode", inline = TRUE)),
                             if (has_plants) checkboxInput("show_plants", "Show the power plants behind this mix", FALSE)),
              leafletOutput("map", height = 600)),
    nav_panel("Power sources",
      layout_columns(col_widths = c(6, 6),
        card(card_header("About each supply option"), uiOutput("options_help")),
        card(card_header(textOutput("mix_title", inline = TRUE)), plotOutput("mix_plot", height = 190, fill = FALSE), tableOutput("mix_tab"),
             uiOutput("mix_note"))),
      table_card("Largest plants in this mix", DTOutput("plant_tab"),
           helpText("Share is the fraction of each MWh the plant supplies under the selected grid option. Emissions are the plant's totals for the data year."))),
    nav_panel("Who is exposed",
      layout_columns(col_widths = c(5, 7),
        card(card_header("Where the deaths fall"), tableOutput("where_tab"),
             card_header("Exposure by group"), uiOutput("grp_ui")),
        table_card("Counties with the most attributable deaths", DTOutput("top_tab")))),
    nav_panel("Compare supply options", DTOutput("cmp_tab"),
              helpText("Same load and location under each supply option. The grid rows use the loss and carbon-free share set in the sidebar."))
  ),
  card(fill = FALSE, card_body(fillable = FALSE, layout_columns(col_widths = c(9, 3), fill = FALSE,
    div(strong("Noise is on its own page. "), "It is experimental. The button carries this proposal's location, backup generators and cooling load to the Noise page."),
    actionButton("pl_to_noise", "Noise for this site", class = "btn-outline-primary btn-sm")))))),
  nav_panel("Existing facilities", ex_ui()),
  nav_panel("Noise (experimental)", ns_ui()),
  nav_panel("Methods and comparisons", navset_card_tab(id = "mc_tabs",
    nav_panel("Methods and limitations", includeHTML("methods.html"), h5("Build report"), verbatimTextOutput("qa")),
    nav_panel("Comparison with Chen et al. (2026)", ch_ui()),
    nav_panel("Comparison with Guidi et al. (2026)", p(class = "mt-3", "The check against Guidi et al. (2026), which reproduces their carbon dioxide total for 403 hyperscale data centers and adds deaths and water, is on the Existing facilities page, because it is also the result for that list of facilities."),
              actionButton("mc_go_hv", "Open the 403 hyperscale data centers", class = "btn-primary btn-sm"))))
)

server <- function(input, output, session) {
  if (is.null(app)) return(invisible())
  nz <- function(x, d) if (is.null(x) || length(x) == 0 || is.na(x)) d else x

  # ---- location: state -> county, or a click on the map ---------------------------------------
  pending <- reactiveVal(default_fips)
  observeEvent(input$state, {
    ch <- counties_in(input$state)
    updateSelectizeInput(session, "fips", choices = ch, selected = if (pending() %in% ch) pending() else ch[[1]])
  }, ignoreInit = TRUE)
  pick_county <- function(id) {
    pending(id); st <- cty$state_name[match(id, cty$fips)]
    if (!identical(st, input$state)) updateSelectInput(session, "state", selected = st) else updateSelectizeInput(session, "fips", selected = id)
  }
  county_at <- function(lon, lat) {                           # row of the county containing a point, or NA
    pt <- st_sfc(st_point(c(lon, lat)), crs = st_crs(cty))
    i <- tryCatch(suppressMessages(st_intersects(pt, cty))[[1]], error = function(e) integer())
    if (length(i)) i[1] else NA_integer_
  }
  observeEvent(input$map_click, {
    if (identical(input$loc_mode, "latlon")) {
      updateNumericInput(session, "lat", value = round(input$map_click$lat, 4)); updateNumericInput(session, "lon", value = round(input$map_click$lng, 4))
    } else { i <- county_at(input$map_click$lng, input$map_click$lat); if (!is.na(i)) pick_county(cty$fips[i]) }
  })
  sent <- reactiveVal(NULL)                                   # a point handed over from another page
  handover <- function(v) if (identical(input$loc_mode, "latlon")) { updateNumericInput(session, "lat", value = round(v[1], 4)); updateNumericInput(session, "lon", value = round(v[2], 4)) } else sent(v)
  observeEvent(input$loc_mode, {                              # start the coordinates at the county already chosen
    if (input$loc_mode == "latlon" && !is.null(sent())) { v <- sent(); sent(NULL)
      updateNumericInput(session, "lat", value = round(v[1], 4)); updateNumericInput(session, "lon", value = round(v[2], 4))
    } else if (input$loc_mode == "latlon" && input$fips %in% cty$fips) { i <- match(input$fips, cty$fips)
      updateNumericInput(session, "lat", value = round(cty$lat[i], 4)); updateNumericInput(session, "lon", value = round(cty$lon[i], 4)) }
  }, ignoreInit = TRUE)
  site <- reactive({
    if (identical(input$loc_mode, "latlon")) {
      lat <- as.numeric(nz(input$lat, NA)); lon <- as.numeric(nz(input$lon, NA))
      validate(need(is.finite(lat) && is.finite(lon), "Enter a latitude and a longitude."))
      i <- county_at(lon, lat); validate(need(!is.na(i), "That point is outside the contiguous United States."))
      list(i = i, lon = lon, lat = lat)
    } else { req(input$fips %in% cty$fips); i <- match(input$fips, cty$fips); list(i = i, lon = cty$lon[i], lat = cty$lat[i]) }
  })
  site_cell <- reactive(locate_cell(app, site()$lon, site()$lat))
  output$latlon_note <- renderUI({
    s <- site(); k <- site_cell()
    helpText(sprintf("This point is in %s, %s.%s The exact point sets the model grid cell that on-site emissions are released in; grid-supplied results depend on the grid region.",
                     cty$name[s$i], cty$state[s$i], if (!is.na(k)) sprintf(" Model grid cell here: %s km.", app$cells$km[k]) else ""))
  })
  observeEvent(input$preset, {
    p <- PRESETS[[input$preset]]; if (input$preset == "custom") return()
    updateRadioButtons(session, "basis", selected = p$basis); updateSliderInput(session, "lf", value = p$lf)
    updateNumericInput(session, "pue", value = p$pue); updateNumericInput(session, "wue", value = p$wue)
  }, ignoreInit = TRUE)
  observeEvent(input$onsite_preset, {
    o <- ONSITE[[input$onsite_preset]]
    updateNumericInput(session, "os_co2", value = o$co2); updateNumericInput(session, "os_nox", value = o$nox)
    updateNumericInput(session, "os_so2", value = o$so2); updateNumericInput(session, "os_pm", value = o$pm25)
    updateNumericInput(session, "os_water", value = o$water)
  }, ignoreInit = TRUE)

  observeEvent(region(), {
    m <- mixdf[mixdf$subrgn == region(), ][1, ]
    if (!is.null(m$grid_loss) && is.finite(m$grid_loss)) updateSliderInput(session, "loss", value = round(100 * m$grid_loss, 1))
  })
  output$loss_help <- renderUI({
    m <- mixdf[mixdf$subrgn == region(), ][1, ]
    helpText(if (!is.null(m$grid_loss) && is.finite(m$grid_loss))
      sprintf("Electricity lost between the power plants and the meter, so more is generated than is used. The default, %.1f%%, is EPA eGRID2023's grid gross loss for the %s interconnection.", 100 * m$grid_loss, m$interconnect)
      else "Electricity lost between the power plants and the meter, so more is generated than is used.")
  })
  output$custom_ui <- renderUI({
    d <- default_shares(app, region()); input$cs_reset
    d <- d[d >= 0.005]                                       # fuels under 0.5% of generation stay at their current share
    tagList(lapply(names(d), function(f) sliderInput(paste0("cs_", f), FUEL_LABELS[[f]], min = 0, max = 100, value = round(200 * d[[f]]) / 2, step = 0.5, post = "%")),
            actionLink("cs_reset", "Reset to the region's current mix"), uiOutput("cs_sum"))
  })
  shares <- reactive({
    d <- default_shares(app, region())
    v <- vapply(names(d), function(f) if (d[[f]] >= 0.005) as.numeric(nz(input[[paste0("cs_", f)]], 100 * d[[f]])) else 100 * d[[f]], 0)
    if (sum(v) <= 0) d else setNames(v / sum(v), names(d))
  })
  output$cs_sum <- renderUI({
    d <- default_shares(app, region()); big <- names(d)[d >= 0.005]
    v <- vapply(big, function(f) as.numeric(nz(input[[paste0("cs_", f)]], NA)), 0)
    now <- grid_mix(app, region(), "custom", shares())$rates$co2_kg_mwh; base <- grid_mix(app, region(), "custom", d)$rates$co2_kg_mwh
    helpText(sprintf("The sliders add to %s%%; shares are rescaled to 100%%. This mix: %s kg CO2/MWh (the region today: %s). Fuels that supply under 0.5%% of the region's electricity are held at their current share.",
                     if (anyNA(v)) "100" else sig(sum(v), 4), sig(now, 3), sig(base, 3)))
  })

  host <- reactive(cty[site()$i, ])
  region <- reactive(if (nzchar(nz(input$subrgn, ""))) input$subrgn else host()$subrgn)
  energy <- reactive(load_energy(max(nz(input$mw, 0), 0), input$basis, max(nz(input$pue, 1), 1), input$lf))
  args <- reactive({
    e <- energy()
    list(fips = host()$fips, twh = e$twh, it_twh = e$it_twh, subrgn = region(), loss = input$loss / 100,
         clean_share = input$clean / 100, beta = CRF[[input$crf]]$beta, wue = max(nz(input$wue, 0), 0),
         onsite = list(co2 = nz(input$os_co2, 0), nox = nz(input$os_nox, 0), so2 = nz(input$os_so2, 0),
                       pm25 = nz(input$os_pm, 0), water = nz(input$os_water, 0)),
         onsite_height = nz(input$os_h, 60), shares = shares(), site_cell = site_cell(),
         gensets = if (isTRUE(input$gs_on)) list(n = max(nz(input$gs_n, 0), 0), kw = max(nz(input$gs_kw, 0), 0), hours = max(nz(input$gs_hours, 0), 0),
                                                 load = min(max(nz(input$gs_load, 0), 0), 100) / 100, rates = GENSETS[[nz(input$gs_tier, "tier2")]],
                                                 height_m = max(nz(input$gs_h, 10), 0)))
  })
  # generator count follows the facility size until the user types one
  gs_touched <- reactiveVal(FALSE)
  observeEvent(input$gs_n, if (!identical(input$gs_n, gs_auto())) gs_touched(TRUE), ignoreInit = TRUE)
  gs_auto <- reactive(ceiling(energy()$facility_mw * 1000 / max(nz(input$gs_kw, 2500), 1)) + 1)
  observeEvent(gs_auto(), if (!gs_touched()) updateNumericInput(session, "gs_n", value = gs_auto()))
  res <- reactive(do.call(impact, c(list(app = app, scenario = input$scenario), args())))
  mix_row <- function(m) mixdf[mixdf$subrgn == region() & mixdf$mix == m, ]

  output$region_note <- renderUI({
    auto <- !nzchar(nz(input$subrgn, ""))
    div(class = "small alert alert-light py-2 mb-1", strong("Grid region: "), region_label(region()), br(),
        if (auto) "Found automatically from the county." else "Set by hand in Advanced settings.")
  })
  output$scenario_help <- renderUI({
    s <- input$scenario; info <- OPTION_INFO[[s]]
    extra <- if (s %in% c("avg", "nb")) {
      m <- mix_row(s)
      sprintf("In %s this mix is %s, at %s kg CO2 per MWh.", region(), fuel_text(m), sig(m$co2_kg_mwh, 3))
    } else if (s == "custom") sprintf("Starts at the current mix of %s. Move the sliders below.", region())
    div(class = "small alert alert-light py-2", p(class = "mb-1", info$what), if (!is.null(extra)) p(class = "mb-1", strong(extra)),
        p(class = "mb-0 text-muted", info$use, " See the Power sources tab."))
  })

  # ---- value boxes ----------------------------------------------------------------------------
  output$vb_twh <- renderText(sprintf("%s TWh/yr", sig(energy()$twh, 3)))
  output$vb_twh_sub <- renderText({
    t <- res()$totals
    sprintf("%s MW facility; %s TWh generated; %s%% of all contiguous-US generation",
            fmt(energy()$facility_mw), sig(t$gen_twh, 3), sig(100 * t$gen_twh / app$meta$all_gen_twh, 2))
  })
  output$vb_co2 <- renderText(sprintf("%s kt/yr", sig(res()$totals$co2_t / 1e3, 3)))
  output$vb_co2_sub <- renderText({ t <- res()$totals
    paste0(sprintf("NOx %s t, SO2 %s t, primary PM2.5 %s t per year", sig(t$nox_t, 3), sig(t$so2_t, 3), sig(t$pm25_t, 3)),
           if (t$genset_mwh > 0) sprintf("; generators: %s kt CO2, %s t NOx", sig(t$genset_co2_t / 1e3, 2), sig(t$genset_nox_t, 2)) else "") })
  output$vb_deaths <- renderText(sprintf("%s per year", sig(res()$totals$deaths, 2)))
  output$vb_deaths_sub <- renderText({ t <- res()$totals
    paste0(sprintf("$%s million/yr at the chosen VSL; mean increment %s ng/m3 across the US population",
                   sig(t$deaths * nz(input$vsl, 0), 2), sig(t$pw_ugm3 * 1e3, 2)),
           if (t$genset_mwh > 0) sprintf("; %s of the deaths from backup generators (%s MWh/yr)", sig(t$genset_deaths, 2), fmt(t$genset_mwh)) else "",
           { g <- res()$ses; if (!is.null(g) && is.finite(g$deaths[1]) && t$deaths > 0) sprintf(". Population: the air model's own, about 2010. With 2019-2023 population: %s deaths", sig(g$deaths[1], 2)) else ". Population: the air model's own, about 2010" }) })
  output$vb_water <- renderText({ t <- res()$totals; sprintf("%s ML/yr", sig(t$water_site_ML + t$water_gen_cons_ML, 3)) })
  output$vb_water_sub <- renderText({ t <- res()$totals
    sprintf("%s on site, %s at power plants%s (1 ML = 264,000 US gal)", sig(t$water_site_ML, 3), sig(t$water_gen_cons_ML, 3),
            if (is.na(t$water_gen_with_ML)) "" else sprintf("; %s ML withdrawn there", sig(t$water_gen_with_ML, 3))) })

  # ---- map ------------------------------------------------------------------------------------
  # Counties when zoomed out; the model's own grid cells (1-48 km) once few
  # enough of them are in view.
  output$map <- renderLeaflet({
    q <- parseQueryString(isolate(session$clientData$url_search))
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 3)) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      addMapPane("pm", zIndex = 410) |> addMapPane("top", zIndex = 430)       # site, region and plants stay above the colours
    v <- suppressWarnings(as.numeric(c(q$lng, q$lat, q$zoom)))
    if (length(v) == 3 && all(is.finite(v))) setView(m, v[1], v[2], v[3]) else fitBounds(m, -124.8, 24.5, -66.9, 49.4)
  })
  output$map_note <- renderUI({
    gs <- if (isTRUE(input$gs_on)) " Backup generator emissions are in the totals and the Who is exposed tab, not on this map." else ""
    if (input$scenario == "onsite") div(class = "alert alert-warning", paste0("On-site generation: no downwind map. The map needs the full matrix row for the site, which this version does not store; totals and the Who is exposed tab are available.", gs))
    else if (input$scenario == "clean") div(class = "alert alert-info", paste0("No operational emissions from the electricity supply in this scenario.", gs))
    else if (nzchar(gs)) div(class = "alert alert-light", trimws(gs))
  })
  bounds <- debounce(reactive(input$map_bounds), 350)
  in_view <- reactive({
    b <- bounds(); r <- res()$totals
    if (!has_cells || is.null(b) || !(r$col %in% colnames(app$cells$F)) || r$gen_twh <= 0 || nz(input$map_zoom, 4) < 7) return(NULL)
    px <- 0.05 * (b$east - b$west); py <- 0.05 * (b$north - b$south)
    idx <- which(app$cells$clng > b$west - px & app$cells$clng < b$east + px & app$cells$clat > b$south - py & app$cells$clat < b$north + py)
    if (!length(idx) || length(idx) > MAX_CELLS) NULL else idx
  })
  mode <- reactiveVal("counties")
  observe({ m <- if (is.null(in_view())) "counties" else "cells"; if (!identical(m, isolate(mode()))) mode(m) })
  output$map_mode <- renderText({
    r <- res()$totals
    if (is.na(r$col) || !has_cells) ""
    else if (r$col == "custom") "Showing counties. A mix you set yourself is mapped by county only."
    else if (mode() == "cells") "Showing the model's own grid cells (1 to 48 km). Zoom out for counties."
    else if (nz(input$map_zoom, 4) >= 7) "Showing counties. Zoom in a little more to see the model's grid cells."
    else "Showing counties. Zoom in on an area to see the model's grid cells (1 km in cities, up to 48 km in rural areas)."
  })
  pal_for <- function(r) {                                     # one colour scale for both levels, in ng/m3
    cv <- if (has_cells) cell_values(app, r, 1) else NULL
    top <- if (!is.null(cv)) max(cv$dpm_ugm3) * 1e3 else max(r$county$dpm_ugm3, na.rm = TRUE) * 1e3
    list(top = top, pal = colorNumeric("YlOrRd", domain = log10(top) + c(-3, 0), na.color = "#f0f0f0"))
  }
  map_ready <- reactiveVal(FALSE)                              # the map is on the second tab, so it does not exist at start-up
  observeEvent(input$map_bounds, map_ready(TRUE), once = TRUE)
  observe({                                                    # county layer
    req(map_ready()); r <- res(); req(mode() == "counties")
    proxy <- leafletProxy("map") |> clearGroup("pm") |> clearControls()
    if (!is.null(r$county) && max(r$county$dpm_ugm3, na.rm = TRUE) > 0) {
      v <- r$county$dpm_ugm3 * 1e3; P <- pal_for(r); lv <- pmin(log10(pmax(v, P$top / 1000)), log10(P$top))
      proxy |>
        addPolygons(data = cty, group = "pm", options = pathOptions(pane = "pm"), weight = 0.3, color = "#888", fillOpacity = 0.8, fillColor = P$pal(lv),
                    label = sprintf("%s, %s: +%s ng/m3, %s deaths/yr", cty$name, cty$state, sig(v, 2), sig(r$county$deaths, 2))) |>
        addLegend("bottomright", pal = P$pal, values = log10(P$top) + c(-3, 0), title = "PM2.5 increment (ng/m3)",
                  labFormat = labelFormat(transform = function(x) signif(10^x, 2)))
    } else {
      proxy |> addPolygons(data = cty, group = "pm", options = pathOptions(pane = "pm"), weight = 0.3, color = "#888", fillOpacity = 0.2, fillColor = "#f0f0f0",
                           label = paste0(cty$name, ", ", cty$state))
    }
  })
  observe({                                                    # grid-cell layer
    req(map_ready()); idx <- in_view(); req(!is.null(idx)); r <- res(); L <- app$cells
    d <- cell_values(app, r, CRF[[input$crf]]$beta, idx); req(!is.null(d)); v <- d$dpm_ugm3 * 1e3; P <- pal_for(r)
    lv <- pmin(log10(pmax(v, P$top / 1000)), log10(P$top))
    ring <- function(m) as.vector(t(cbind(m[idx, , drop = FALSE], m[idx, 1], NA)))
    leafletProxy("map") |> clearGroup("pm") |> clearControls() |>
      addPolygons(lng = ring(L$lng), lat = ring(L$lat), group = "pm", options = pathOptions(pane = "pm"), stroke = FALSE, fillOpacity = 0.75, fillColor = P$pal(lv),
                  label = sprintf("%s km cell: +%s ng/m3; %s people; %s deaths/yr", d$size_km, sig(v, 2), fmt(d$pop), sig(d$deaths, 2))) |>
      addLegend("bottomright", pal = P$pal, values = log10(P$top) + c(-3, 0), title = "PM2.5 increment (ng/m3)",
                labFormat = labelFormat(transform = function(x) signif(10^x, 2)))
  })
  observe({                                                    # site, region outline, plants
    req(map_ready()); h <- host(); r <- res()$totals
    proxy <- leafletProxy("map") |> clearGroup("site") |> clearGroup("region") |> clearGroup("plants")
    if (!is.na(r$col)) proxy |> addPolylines(data = app$regions[app$regions$subrgn == r$subrgn, ], group = "region", color = "#2c3e50", weight = 2, dashArray = "4", options = pathOptions(pane = "top"))
    if (has_plants && isTRUE(input$show_plants) && !is.na(r$col)) {
      p <- top_plants(60)
      if (nrow(p)) proxy |> addCircleMarkers(lng = p$lon, lat = p$lat, group = "plants", options = pathOptions(pane = "top"), radius = 3 + 13 * sqrt(p$share), weight = 1, color = "#222",
                                             fillColor = unname(ifelse(is.na(PLANT_COLS[p$fuelcat]), "#999999", PLANT_COLS[p$fuelcat])), fillOpacity = 0.85,
                                             label = sprintf("%s (%s, %s): %.1f%% of each MWh", p$name, tolower(p$fuelcat), p$state, 100 * p$share))
    }
    proxy |> addCircleMarkers(lng = site()$lon, lat = site()$lat, group = "site", options = pathOptions(pane = "top"), radius = 7, color = "#000", fillColor = "#18bc9c", fillOpacity = 1, weight = 2,
                              label = paste0("Site: ", h$name, ", ", h$state))
  })

  # ---- power sources --------------------------------------------------------------------------
  plant_mix <- reactive(if (input$scenario == "nb") "nb" else if (input$scenario %in% c("avg", "custom")) "avg" else "nb")
  top_plants <- function(n) {
    if (!has_plants) return(data.frame())
    p <- app$plants[app$plants$subrgn == region(), ]; p$share <- p[[paste0("share_", plant_mix())]]
    p <- p[p$share > 0, ]; p[order(-p$share), ][seq_len(min(n, nrow(p))), ]
  }
  output$options_help <- renderUI({
    tagList(lapply(names(SCENARIOS), function(nm) { i <- OPTION_INFO[[SCENARIOS[[nm]]]]
      div(class = if (SCENARIOS[[nm]] == input$scenario) "border-start border-4 border-success ps-2 mb-3" else "ps-2 mb-3",
          strong(nm), p(class = "mb-1", i$what), p(class = "mb-1", em(i$use)), p(class = "mb-0 text-muted small", "Keep in mind: ", i$caveat)) }))
  })
  output$mix_title <- renderText(sprintf("What the two grid options mean in %s", region_label(region())))
  output$mix_plot <- renderPlot({
    m <- rbind(mix_row("nb"), mix_row("avg")); sh <- as.matrix(m[, grep("^share_", names(m)), drop = FALSE])
    colnames(sh) <- sub("share_", "", colnames(sh)); sh[!is.finite(sh)] <- 0; sh <- sh[, colSums(sh) > 0.005, drop = FALSE]
    par(mar = c(3, 9.5, 0.5, 8), xpd = NA)
    barplot(t(sh) * 100, horiz = TRUE, names.arg = c("Plants that respond", "Average of all plants"), las = 1, border = NA,
            col = FUEL_COLS[colnames(sh)], xlab = "", xlim = c(0, 100))
    legend("right", inset = c(-0.23, 0), legend = colnames(sh), fill = FUEL_COLS[colnames(sh)], border = NA, bty = "n", cex = 0.9)
  })
  output$mix_tab <- renderTable({
    m <- rbind(mix_row("nb"), mix_row("avg"))
    data.frame(Option = c("Plants that respond to new load", "Average of all plants"), `Plants` = fmt(m$n_plants),
               `CO2 kg/MWh` = sig(m$co2_kg_mwh, 3), `NOx kg/MWh` = sig(m$nox_kg_mwh, 2), `SO2 kg/MWh` = sig(m$so2_kg_mwh, 2),
               `PM2.5 kg/MWh` = sig(m$pm25_kg_mwh, 2), `Water L/MWh` = sig(m$wcons_l_mwh, 3), check.names = FALSE)
  })
  output$mix_note <- renderUI(helpText("Fuel shares of the electricity supplied under each option (EPA eGRID2023). The region is the eGRID subregion that contains the county; utility territories do not follow county lines exactly, so it can be changed under Advanced settings."))
  output$plant_tab <- renderDT({
    p <- top_plants(25); validate(need(nrow(p) > 0, "Plant list not available."))
    datatable(data.frame(Plant = p$name, State = p$state, Fuel = tolower(p$fuelcat), `Share of each MWh (%)` = sig(100 * p$share, 2),
                         `Generation (TWh)` = sig(p$gen_twh, 3), `CO2 kg/MWh` = sig(p$co2_kg_mwh, 3), `SO2 (t/yr)` = sig(p$so2_t, 3),
                         `NOx (t/yr)` = sig(p$nox_t, 3), `PM2.5 (t/yr)` = sig(p$pm25_t, 3), check.names = FALSE),
              rownames = FALSE, options = list(dom = "tp", pageLength = 10, ordering = FALSE, scrollX = TRUE),
              caption = sprintf("%s, %s", region_label(region()), names(SCENARIOS)[match(plant_mix(), SCENARIOS)]))
  })

  # ---- who is exposed ------------------------------------------------------------------------
  output$where_tab <- renderTable({
    t <- res()$totals; h <- host(); validate(need(!is.na(t$deaths_host_county), "Not available for this supply option."))
    data.frame(Where = c(paste0(h$name, ", ", h$state, " (host county)"), paste0("Rest of ", h$state), "Other states", "Total"),
               `Deaths per year` = sig(c(t$deaths_host_county, t$deaths_host_state - t$deaths_host_county, t$deaths - t$deaths_host_state, t$deaths), 2),
               Share = c(sprintf("%.1f%%", 100 * c(t$deaths_host_county, t$deaths_host_state - t$deaths_host_county, t$deaths - t$deaths_host_state) / t$deaths), ""),
               check.names = FALSE)
  })
  output$grp_ui <- renderUI({
    if (!is.null(app$ses)) tagList(
      radioButtons("grp_set", NULL, names(SES_SETS), inline = TRUE),
      plotOutput("ses_plot", height = 260, fill = FALSE), tableOutput("ses_tab"),
      helpText("Population-weighted PM2.5 increment for each group, relative to everyone in the contiguous US. ",
               "Each of about 238,000 census block groups takes the model grid cells it overlaps (1 to 48 km), and is counted with its ",
               "people from the American Community Survey 2019-2023. Income fifths rank block groups by median household income, ",
               "each fifth holding a fifth of the people. Deaths use the model's baseline mortality rates."))
    else tagList(plotOutput("grp_plot", height = 260, fill = FALSE),
                 helpText("Population-weighted PM2.5 increment, relative to the average for everyone (model-grid populations)."))
  })
  ses_rows <- reactive({
    d <- res()$ses
    validate(need(!is.null(d) && d$dpm_ugm3[1] > 0,
                  if (input$scenario == "onsite" && is.null(app$og)) "For on-site generation this needs data/onsite_groups.rds (see the README)."
                  else "No emissions in this supply option."))
    d[d$group %in% SES_SETS[[nz(input$grp_set, names(SES_SETS)[1])]], ]
  })
  output$ses_plot <- renderPlot({
    d <- ses_rows(); r <- rev(d$ratio); lab <- rev(d$label); n <- length(r)
    # labels sit above each bar, so the chart works at any width
    par(mar = c(4, 1, 0.5, 1)); xm <- max(1.3, max(r) * 1.15)
    plot(NA, xlim = c(0, xm), ylim = c(0.4, n + 0.6), yaxt = "n", ylab = "", xlab = "Exposure relative to everyone", bty = "n")
    y <- seq_len(n); rect(0, y - 0.38, r, y - 0.02, col = "#2c3e50", border = NA)
    text(0, y + 0.2, lab, adj = 0, cex = 0.85, xpd = NA); text(r, y - 0.2, sprintf("%.2f", r), pos = 4, cex = 0.85, xpd = NA)
    abline(v = 1, lty = 2)
  })
  output$ses_tab <- renderTable({
    d <- ses_rows()
    data.frame(Group = d$label, People = fmt(d$pop), `PM2.5 increment (ng/m3)` = sig(d$dpm_ugm3 * 1e3, 3),
               `Deaths per year` = sig(d$deaths, 2), `Deaths per million people` = sig(d$deaths_per_million, 2), check.names = FALSE)
  })
  output$grp_plot <- renderPlot({
    g <- res()$groups; validate(need(!is.null(g) && g[["Total"]] > 0, "Not available for this supply option."))
    r <- g[-1] / g[["Total"]]; lab <- ifelse(names(r) %in% names(GROUP_LABELS), GROUP_LABELS[names(r)], names(r))
    par(mar = c(4, 9, 1, 2)); b <- barplot(rev(r), horiz = TRUE, names.arg = rev(lab), las = 1, col = "#2c3e50", border = NA,
                                         xlab = "Exposure relative to the population average", xlim = c(0, max(1.25, max(r) * 1.1)))
    abline(v = 1, lty = 2); text(rev(r), b, sprintf("%.2f", rev(r)), pos = 4, xpd = NA)
  })
  output$top_tab <- renderDT({
    d <- res()$county; validate(need(!is.null(d), "Not available for this supply option."))
    d <- d[order(-d$deaths), ][1:min(25, nrow(d)), ]
    datatable(data.frame(County = paste0(d$name, ", ", d$state), Population = fmt(d$pop), `PM2.5 increment (ng/m3)` = sig(d$dpm_ugm3 * 1e3, 3),
                         `Deaths per year` = sig(d$deaths, 2), check.names = FALSE),
              rownames = FALSE, options = list(dom = "tp", pageLength = 12, ordering = FALSE))
  })

  # ---- comparison -----------------------------------------------------------------------------
  output$cmp_tab <- renderDT({
    t <- do.call(compare_scenarios, c(list(app = app), args()))
    datatable(data.frame(`Supply option` = names(SCENARIOS), `CO2 (kt/yr)` = sig(t$co2_t / 1e3, 3), `NOx (t/yr)` = sig(t$nox_t, 3),
                         `SO2 (t/yr)` = sig(t$so2_t, 3), `Primary PM2.5 (t/yr)` = sig(t$pm25_t, 3), `PM2.5 deaths/yr` = sig(t$deaths, 2),
                         `Water on site (ML/yr)` = sig(t$water_site_ML, 3), `Water at generation (ML/yr)` = sig(t$water_gen_cons_ML, 3), check.names = FALSE),
              rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })
  # ---- Guidi et al. (2026) comparison page (the Harvard hyperscale study) ----------------------------------------------------------------
  if (!is.null(hv)) {
    hk <- reactive(hv$u[[nz(input$hv_u, "central")]] / hv$u_central)        # every quantity scales with the load coefficient
    output$hv_twh <- renderText(sprintf("%s TWh/yr", sig(sum(hv$ba$twh) * hk(), 3)))
    output$hv_co2_theirs <- renderText(sprintf("%s Mt/yr", fmt(sum(hv$ba$co2_mt_harvard) * hk(), 2)))
    output$hv_co2_ours <- renderText(sprintf("%s Mt/yr", fmt(sum(hv$ba$co2_mt) * hk(), 2)))
    output$hv_co2_diff <- renderText(sprintf("difference %.3f%% in total; at most %.3f%% in any balancing authority",
                                             100 * (sum(hv$ba$co2_mt) / sum(hv$ba$co2_mt_harvard) - 1), max(abs(hv$ba$co2_diff_pct[hv$ba$co2_mt_harvard > 0]))))
    output$hv_deaths <- renderText(sprintf("%s to %s", fmt(sum(hv$ba$deaths_krewski) * hk()), fmt(sum(hv$ba$deaths_lepeule) * hk())))
    output$hv_deaths_sub <- renderText(sprintf("Krewski to Lepeule response functions; %s per TWh at Krewski; mean increment %s ng/m3",
                                               sig(sum(hv$ba$deaths_krewski) / sum(hv$ba$twh), 2), sig(hv$groups$pw_ng_m3[hv$groups$group == "Total"] * hk(), 3)))
    output$hv_water <- renderText(sprintf("%s GL/yr", fmt(sum(hv$ba$water_cons_ML) * hk() / 1e3)))
    output$hv_water_sub <- renderText(sprintf("%s billion US gal; %s GL withdrawn. On-site cooling water not included.",
                                              fmt(sum(hv$ba$water_cons_ML) * hk() * 1e6 / 3.785411784 / 1e9, 1), fmt(sum(hv$ba$water_with_ML) * hk() / 1e3)))
    output$hv_em <- renderText(sprintf("%s / %s / %s t", fmt(sum(hv$ba$so2_t) * hk()), fmt(sum(hv$ba$nox_t) * hk()), fmt(sum(hv$ba$pm25_t) * hk())))
    output$hv_map <- renderLeaflet({
      i <- match(cty$fips, hv$county$fips); v <- hv$county$pw_ng_m3[i] * hk(); dth <- hv$county$deaths_krewski[i] * hk()
      top <- max(v, na.rm = TRUE); pal <- colorNumeric("YlOrRd", domain = log10(top) + c(-2, 0), na.color = "#f0f0f0")
      leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 3)) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |> fitBounds(-124.8, 24.5, -66.9, 49.4) |>
        addPolygons(data = cty, weight = 0.3, color = "#888", fillOpacity = 0.8, fillColor = pal(pmax(log10(v), log10(top) - 2)),
                    label = sprintf("%s, %s: +%s ng/m3, %s deaths/yr", cty$name, cty$state, sig(v, 2), sig(dth, 2))) |>
        addLegend("bottomright", pal = pal, values = log10(top) + c(-2, 0), title = "ng/m3", labFormat = labelFormat(transform = function(x) signif(10^x, 2)))
    })
    output$hv_state_plot <- renderPlot({
      s <- hv$state; s <- s[order(-(s$hdc_twh / sum(s$hdc_twh) + s$deaths_krewski / sum(s$deaths_krewski))), ][1:14, ]
      m <- rbind(`Share of the fleet's electricity use` = 100 * s$hdc_twh / sum(hv$state$hdc_twh), `Share of the deaths` = 100 * s$deaths_krewski / sum(hv$state$deaths_krewski))
      par(mar = c(4, 3.5, 1, 1)); barplot(m[, ncol(m):1], beside = TRUE, horiz = TRUE, names.arg = rev(s$state), las = 1, col = c("#2c3e50", "#e74c3c"), border = NA, xlab = "% of national total")
      legend("bottomright", legend = rownames(m), fill = c("#2c3e50", "#e74c3c"), border = NA, bty = "n")
    })
    output$hv_ba_tab <- renderDT({
      b <- hv$ba; k <- hk()
      datatable(data.frame(`Balancing authority` = sprintf("%s (%s)", b$ba, b$baname), Facilities = b$n_facilities, `TWh` = sig(b$twh * k, 3),
                           `CO2 theirs (Mt)` = fmt(b$co2_mt_harvard * k, 3), `CO2 this tool (Mt)` = fmt(b$co2_mt * k, 3), `Difference (%)` = sprintf("%.3f", abs(round(b$co2_diff_pct, 3))),
                           `Added: PM2.5 deaths/yr` = sig(b$deaths_krewski * k, 2), `Added: deaths per TWh` = sig(b$deaths_krewski / b$twh, 2),
                           `Added: SO2 (t)` = sig(b$so2_t * k, 3), `Added: water consumed (ML)` = sig(b$water_cons_ML * k, 3), check.names = FALSE),
                rownames = FALSE, options = list(dom = "tp", pageLength = 12, ordering = FALSE, scrollX = TRUE))
    })
    output$hv_state_tab <- renderDT({
      s <- hv$state; k <- hk()
      datatable(data.frame(State = s$state, `Hyperscale facilities` = s$hdc_facilities, `Electricity used there (TWh)` = sig(s$hdc_twh * k, 3),
                           `PM2.5 deaths there/yr` = sig(s$deaths_krewski * k, 2), `Mean increment (ng/m3)` = sig(s$pw_ng_m3 * k, 3), check.names = FALSE),
                rownames = FALSE, options = list(dom = "tp", pageLength = 10, ordering = TRUE))
    })
    output$hv_grp_plot <- renderPlot({
      g <- hv$groups[hv$groups$group != "Total", ]; lab <- ifelse(g$group %in% names(GROUP_LABELS), GROUP_LABELS[g$group], g$group)
      par(mar = c(4, 9, 1, 2)); b <- barplot(rev(g$relative), horiz = TRUE, names.arg = rev(lab), las = 1, col = "#2c3e50", border = NA,
                                           xlab = "Exposure relative to the population average", xlim = c(0, max(1.3, max(g$relative) * 1.1)))
      abline(v = 1, lty = 2); text(rev(g$relative), b, sprintf("%.2f", rev(g$relative)), pos = 4, xpd = NA)
    })
  }

  # ---- Virginia data centers page ---------------------------------------------------------------
  if (!is.null(va)) {
    VS <- va$sites; num <- function(x) suppressWarnings(as.numeric(x))
    VS$mw <- num(VS$total_ekw) / 1e3; VS$nox_tpy <- num(VS$nox_tpy); VS$geo <- !grepl("^county", VS$placed)
    yn <- function(x) ifelse(x %in% c(TRUE, "TRUE", "True"), "yes", "no")
    output$va_map <- renderLeaflet({
      leaflet(options = leafletOptions(preferCanvas = TRUE)) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-77.5, 38.93, 10)
    })
    # The map sits on a tab that is hidden at start, so it does not exist yet when the app loads. Sites are drawn once the
    # browser reports the map (its bounds), and again whenever a control changes.
    va_ready <- reactiveVal(FALSE)
    observeEvent(input$va_map_bounds, va_ready(TRUE), once = TRUE)
    observeEvent(input$va_view, {
      req(va_ready())
      if (input$va_view == "all") leafletProxy("va_map") |> fitBounds(min(VS$lon, na.rm = TRUE), min(VS$lat, na.rm = TRUE), max(VS$lon, na.rm = TRUE), max(VS$lat, na.rm = TRUE))
      else leafletProxy("va_map") |> setView(-77.5, 38.93, 10)
    }, ignoreInit = TRUE)
    observe({
      req(va_ready(), input$va_col, input$va_ring, input$va_case)
      v <- switch(input$va_col, nox = VS$nox_tpy, deaths = num(VS$deaths_max), mw = VS$mw)
      pal <- colorNumeric("YlOrRd", domain = range(v, na.rm = TRUE), na.color = "#bbbbbb")
      ttl <- c(nox = "Permitted NOx (short tons/yr)", deaths = "Deaths/yr, permitted max", mw = "Generators (MW)")[[input$va_col]]
      pop <- sprintf("<b>%s</b> (%s)<br>%s, issued %s<br>%s engines, %s MW%s<br>Permitted NOx %s short tons/yr; %s deaths/yr at the maximum<br>SCR on %s engines; grid-emergency use: %s; testing window: %s<br>Placed at: %s",
                     htmltools::htmlEscape(VS$site), VS$registration, VS$locality, VS$issued, fmt(num(VS$engines)), sig(VS$mw, 3),
                     ifelse(is.na(VS$model_family), "", paste0(" (", VS$model_family, ")")), sig(VS$nox_tpy, 3), sig(num(VS$deaths_max), 2),
                     fmt(num(VS$scr_engines)), yn(VS$grid_emergency_use), ifelse(is.na(VS$testing_window) | VS$testing_window == "", "-", VS$testing_window), VS$placed)
      r <- 4 + 10 * sqrt(pmax(ifelse(is.na(VS$mw), 0, VS$mw), 0) / max(VS$mw, na.rm = TRUE))
      p <- leafletProxy("va_map") |> clearGroup("sites") |> clearGroup("rings") |> clearControls()
      if (input$va_ring != "none") {
        for (lv in c(45, 55)) {
          col <- sprintf("d%d_%s_%s", lv, input$va_ring, input$va_case); d <- num(VS[[col]]); k <- which(VS$geo & is.finite(d) & d > 0)
          if (length(k)) p <- p |> addCircles(lng = VS$lon[k], lat = VS$lat[k], radius = d[k], group = "rings", stroke = FALSE,
                                              fillColor = if (lv == 55) "#a8202f" else "#f59e72", fillOpacity = if (lv == 55) 0.25 else 0.15)
        }
      }
      p |> addCircleMarkers(lng = VS$lon, lat = VS$lat, radius = r, group = "sites", color = "#333", weight = 1,
                            fillColor = pal(v), fillOpacity = ifelse(VS$geo, 0.9, 0), popup = pop) |>
        addLegend("bottomright", pal = pal, values = v[is.finite(v)], title = ttl)
    })
    output$va_cases <- renderTable({
      g <- VS[is.finite(num(VS$deaths_grid)), ]; st <- 0.90718474; bo <- CRF$orellano$beta / CRF$krewski$beta
      tot <- function(d, col) if (is.null(d[[col]])) NA_real_ else sum(num(d[[col]]), na.rm = TRUE)
      rows <- list(list(sprintf("Reported level (Loudoun 2025), all %d permits", nrow(VS)), VS, "nox_rep", "deaths_rep"),
                   list(sprintf("Routine testing, %d permits with equipment", nrow(g)), g, "nox_test", "deaths_test"),
                   list("Testing + 50 h grid support, same permits", g, "nox_grid", "deaths_grid"),
                   list("Permitted maximum, same permits", g, NA, "deaths_max"),
                   list(sprintf("Permitted maximum, all %d permits", nrow(VS)), VS, NA, "deaths_max"))
      d <- do.call(rbind, lapply(rows, function(r) { k <- tot(r[[2]], r[[4]])
        data.frame(Case = r[[1]], `NOx (t/yr)` = fmt(if (is.na(r[[3]])) sum(r[[2]]$nox_tpy, na.rm = TRUE) * st else tot(r[[2]], r[[3]])),
                   `Krewski (main)` = sig(k, 3), `Orellano` = sig(k * bo, 3), `Krewski, 2012 chemistry` = sig(tot(r[[2]], paste0(r[[4]], "_chem")), 3), check.names = FALSE) }))
      if (!any(is.finite(num(VS$deaths_rep)))) d <- d[-1, ]
      d
    }, striped = TRUE, spacing = "s", align = "lrrrr")
    output$va_reported <- renderTable({
      rp <- va$reported; req(rp); lo <- VS[VS$fips == "51107", ]; lg <- lo[is.finite(num(lo$deaths_grid)), ]; st <- 0.90718474
      cn <- function(pl) rp$reported_tons[rp$scope == "county" & rp$pollutant == pl]
      fa <- function(pl, col) rp[[col]][rp$scope == "facility" & rp$pollutant == pl]
      rows <- list(c("Loudoun County: permits allow", sprintf("%d permits", nrow(lo)), fmt(sum(lo$nox_tpy, na.rm = TRUE)), "100%"),
                   c("Loudoun: testing + 50 h grid support (estimate)", sprintf("%d with equipment", nrow(lg)), fmt(sum(num(lg$nox_grid)) / st), sprintf("%.0f%%", 100 * sum(num(lg$nox_grid)) / st / sum(lo$nox_tpy, na.rm = TRUE))),
                   c("Loudoun: routine testing (estimate)", sprintf("%d with equipment", nrow(lg)), fmt(sum(num(lg$nox_test)) / st), sprintf("%.0f%%", 100 * sum(num(lg$nox_test)) / st / sum(lo$nox_tpy, na.rm = TRUE))),
                   c("Loudoun: reported to DEQ for 2025", "all data centers", fmt(cn("nox"), 1), sprintf("%.0f%%", 100 * cn("nox") / sum(lo$nox_tpy, na.rm = TRUE))))
      if (length(fa("nox", "reported_tons"))) rows <- c(rows, list(c("Vantage VA2: reported for 2025", sprintf("limit %s", fmt(fa("nox", "permitted_tons"), 1)), fmt(fa("nox", "reported_tons"), 1),
                                                                    sprintf("%.0f%%", 100 * fa("nox", "reported_tons") / fa("nox", "permitted_tons")))))
      d <- as.data.frame(do.call(rbind, rows)); names(d) <- c("", "Covers", "NOx (short tons/yr)", "Share of limit"); d
    }, striped = TRUE, spacing = "s", align = "llrr")
    output$va_checks <- renderTable({
      v <- va$validation; rel <- function(a, b) abs(ifelse(is.na(a), 0, as.numeric(a)) - b) / b; src <- sub(" \\(.*", "", VS$placed)
      src[grepl("^county", src)] <- "county centre (not located)"; src[grepl("^geocoded", src)] <- "Census geocoder, permit address"
      tb <- sort(table(src), decreasing = TRUE)
      d <- data.frame(Item = paste("Permits placed by:", names(tb)), Result = as.character(as.integer(tb)))
      if (!is.null(v)) d <- rbind(data.frame(Item = c("Permits read again by hand", "NOx limit read exactly", "Engine count exact / within 5%", "Rated kW within 0.5%",
                                                        "Engines missed in the sample", "Permits corrected by hand"),
                                             Result = c(nrow(v), sprintf("%d of %d", sum(rel(v$nox_parser, v$nox_hand) < 1e-6), nrow(v)),
                                                        sprintf("%d / %d of %d", sum(v$engines_parser == v$engines_hand), sum(rel(v$engines_parser, v$engines_hand) <= 0.05), nrow(v)),
                                                        sprintf("%d of %d", sum(rel(v$kw_parser, v$kw_hand) <= 0.005), nrow(v)),
                                                        sprintf("%.1f%% (%.1f%% of rated kW)", 100 * (1 - sum(v$engines_parser) / sum(v$engines_hand)), 100 * (1 - sum(v$kw_parser, na.rm = TRUE) / sum(v$kw_hand))),
                                                        sum(VS$equipment_from == "read by hand", na.rm = TRUE))), d)
      d
    }, striped = TRUE, spacing = "s", align = "lr")
    if (!is.null(va$aermod)) {
      output$va_aer_plot <- renderPlot({
        req(input$va_aer_run, input$va_aer_stat); a <- va$aermod[va$aermod$run == input$va_aer_run, ]; r <- va$aermod_runs[va$aermod_runs$run == input$va_aer_run, ]
        no2 <- r$pollutant == "NO2"; lab <- c(h1h = "Highest hour", h8h = "8th-highest daily maximum", period = if (no2) "Mean of all hours" else "Annual mean")
        col <- c(h1h = "#b2182b", h8h = "#ef8a62", period = "#2166ac"); y <- a[[input$va_aer_stat]]; lim <- if (no2) 188 else 5
        par(mar = c(4.2, 4.6, 2.4, 1)); plot(a$distance_m, y, log = "xy", type = "n", xlab = "Distance from the centre of the engine yard (m)",
             ylab = if (no2) expression("NO"[2] * " (" * mu * "g/m"^3 * ")") else expression("Diesel PM (" * mu * "g/m"^3 * ")"), ylim = range(c(y[y > 0], lim)), las = 1)
        grid(col = "grey90", lty = 1)
        for (st in unique(a$stat)) { k <- a$stat == st; o <- order(a$distance_m[k]); lines(a$distance_m[k][o], y[k][o], col = col[[st]], lwd = 2.5, type = "b", pch = 16) }
        abline(h = lim, lty = 2); text(max(a$distance_m), lim, if (no2) "1-hour standard, 188" else "EPA reference concentration, 5", adj = c(1, 1.5), cex = 0.85)
        legend("top", lab[unique(a$stat)], col = col[unique(a$stat)], lwd = 2.5, pch = 16, bty = "n", horiz = TRUE, inset = c(0, -0.13), xpd = TRUE)
      }, res = 96)
      output$va_aer_tab <- renderTable({
        r <- va$aermod_runs
        data.frame(Item = c("Model", "Weather", "Stack, per 2,500 kW engine", "Stack height", "Emission rates", "Layout", "Left out"),
                   Value = c(paste("AERMOD", r$aermod_version[1]), ifelse(is.na(r$weather[1]), "-", sub(" OS_ID.*", "", r$weather[1])), "490 C, 9 m3/s, 0.5 m across (46 m/s)", "10 m at sites; 5, 10, 15 m for one engine",
                             "NOx 6.4 g/kWh (0.67 with SCR in an outage), PM 0.20 g/kWh", "Engines 10 m apart on a square grid", "Building downwash, terrain, background, 1-minute winds"))
      }, striped = TRUE, spacing = "s")
    }
    output$va_terms <- renderTable({
      eng <- sum(num(VS$engines), na.rm = TRUE)
      data.frame(Term = c("Engines fitted with SCR", "Running allowed in grid-operator (PJM) emergencies", "Engines capped at 500 h/yr for all purposes",
                          "Testing restricted in ozone season", "Testing allowed only in set hours", "Annual fuel cap"),
                 Permits = c(sprintf("%s engines (%.0f%%)", fmt(sum(num(VS$scr_engines), na.rm = TRUE)), 100 * sum(num(VS$scr_engines), na.rm = TRUE) / eng),
                             sum(VS$grid_emergency_use %in% c(TRUE, "True", "TRUE")), sum(num(VS$hours_all_purposes) == 500, na.rm = TRUE),
                             sum(VS$ozone_season_limit %in% c(TRUE, "True", "TRUE")), sum(!is.na(VS$testing_window) & VS$testing_window != ""),
                             sprintf("%d (%s million gal/yr)", sum(is.finite(num(VS$fuel_gal_yr))), sig(sum(num(VS$fuel_gal_yr), na.rm = TRUE) / 1e6, 3))))
    }, striped = TRUE, spacing = "s")
    output$va_noise_people <- renderTable({
      pp <- va$people[va$people$group == "pop", ]
      key <- c(test = "Generator test, one engine", outage = "Outage: every generator", cool = "Cooling equipment")
      rows <- expand.grid(level = va$levels, source = names(key), stringsAsFactors = FALSE)
      get <- function(src, lv, cs) fmt(signif(pp$people[pp$source == src & pp$level_dba == lv & pp$case == cs], 2))
      data.frame(Source = key[rows$source], Level = paste0(">= ", rows$level, " dB(A)"),
                 Quieter = mapply(get, rows$source, rows$level, "quiet"), Central = mapply(get, rows$source, rows$level, "central"),
                 Louder = mapply(get, rows$source, rows$level, "loud"), check.names = FALSE, row.names = NULL)
    }, striped = TRUE, spacing = "s", align = "llrrr")
    output$va_noise_methods <- renderTable({
      m <- va$noise_methods; req(!is.null(m)); m <- m[m$case == "central", ]; lab <- unique(m$method_label)
      get <- function(l, src, lv) fmt(signif(m$people[m$method_label == l & m$source == src & m$level_dba == lv], 2))
      data.frame(`Ground and terrain` = ifelse(lab == va$noise_headline, paste(lab, "(used above)"), lab),
                 `Cooling >= 45` = vapply(lab, get, "", "cool", 45), `Cooling >= 55` = vapply(lab, get, "", "cool", 55),
                 `Outage >= 55` = vapply(lab, get, "", "outage", 55), `Test >= 55` = vapply(lab, get, "", "test", 55), check.names = FALSE, row.names = NULL)
    }, striped = TRUE, spacing = "s", align = "lrrrr")
    GRP_LAB <- c(WhiteNoLat = "White, non-Latino", Black = "Black", Asian = "Asian", Latino = "Latino", income_q1 = "Lowest-income fifth", income_q5 = "Highest-income fifth")
    xr <- function(r, d = NULL, unit = "") ifelse(is.na(r), "-", if (is.null(d)) sprintf("x%.2f", r) else sprintf("x%.2f (%+.2g%s)", r, d, unit))
    output$va_who <- renderTable({
      ag <- va$air_groups; k <- match(names(GRP_LAB), ag$group); tot <- match("Total", ag$group)
      du <- (ag$dpm_ugm3[k] - ag$dpm_ugm3[tot]) * 1e3                                          # ng/m3
      dv <- if (is.null(ag$dpm_va_ugm3)) NULL else (ag$dpm_va_ugm3[k] - ag$dpm_va_ugm3[tot]) * 1e3
      data.frame(Group = unname(GRP_LAB), `Among Virginians` = xr(if (is.null(ag$ratio_va)) NA else ag$ratio_va[k], dv),
                 `Whole contiguous US` = xr(ag$ratio[k], du), check.names = FALSE)
    }, striped = TRUE, spacing = "s", align = "lrr")
    output$va_who_note <- renderUI({
      ag <- va$air_groups; tot <- match("Total", ag$group)
      helpText(sprintf("Average PM2.5 from every site at its permitted maximum that reaches each group: as a ratio to the average for everyone, and in brackets the difference from it in ng/m3 (thousandths of a ug/m3). The average for everyone is %s ng/m3 among people living in Virginia%s and %s ng/m3 across the contiguous US, most of whom live far away.",
                       if (is.null(ag$dpm_va_ugm3) || is.na(ag$dpm_va_ugm3[tot])) "-" else sig(ag$dpm_va_ugm3[tot] * 1e3, 2),
                       if (is.null(ag$dpm_va_ugm3) || is.na(ag$dpm_va_ugm3[tot])) " (not built yet, see the README)" else "", sig(ag$dpm_ugm3[tot] * 1e3, 2)),
               "The model's grid here is 1 km or more, so this reflects which parts of the region the sites are in, not which streets are next to them.", SES_NOTE)
    })
    output$va_noise_who <- renderTable({
      pp <- va$people[va$people$source == "cool" & va$people$case == "central" & va$people$level_dba == 45, ]; k <- match(names(GRP_LAB), pp$group)
      pts <- function(ref) if (is.null(ref)) NULL else 100 * (pp$share[k] - ref[k])
      data.frame(Group = unname(GRP_LAB), `Share inside` = sprintf("%.0f%%", 100 * pp$share[k]),
                 `vs Virginia's population` = xr(pp$ratio_to_va[k], pts(pp$va_share), " pts"),
                 `vs the US population` = xr(if (is.null(pp$ratio_to_us)) NA else pp$ratio_to_us[k], pts(pp$us_share), " pts"), check.names = FALSE)
    }, striped = TRUE, spacing = "s", align = "lrrr")
    output$va_noise_who_note <- renderUI({
      d <- num(VS$d45_cool_central); d <- d[VS$geo & is.finite(d) & d > 0]
      n <- va$people$people[va$people$source == "cool" & va$people$case == "central" & va$people$level_dba == 45 & va$people$group == "pop"]
      helpText(sprintf("The %s people living where cooling noise is 45 dB(A) or more in the central case (low-noise chillers). There is no single distance: the contour depends on each site's size. It reaches a median of %s m from a site, %s m at the 90th percentile and %s m at the largest, and neighbouring sites add together.",
                       fmt(signif(n, 3)), fmt(median(d)), fmt(quantile(d, 0.9)), fmt(max(d))),
               "Each ratio is a group's share of those people divided by its share of Virginia's, or the contiguous US's, population; in brackets, the difference between the two shares in percentage points. ", SES_NOTE)
    })
    output$va_tab <- renderDT({
      d <- data.frame(Permit = VS$registration, Site = VS$site, Locality = VS$locality, Issued = VS$issued, Engines = num(VS$engines),
                      MW = round(VS$mw, 1), `Make and model` = VS$model_family, `SCR engines` = num(VS$scr_engines),
                      `Grid emergencies` = yn(VS$grid_emergency_use), `Testing window` = VS$testing_window,
                      `NOx limit (short tons/yr)` = round(VS$nox_tpy, 1), `Deaths/yr at the limit` = signif(num(VS$deaths_max), 2),
                      `Deaths/yr, routine testing` = signif(num(VS$deaths_test), 2),
                      `55 dB(A): test (m)` = num(VS$d55_test_central), `55 dB(A): outage (m)` = num(VS$d55_outage_central),
                      `55 dB(A): cooling (m)` = num(VS$d55_cool_central), Located = ifelse(grepl("^county", VS$placed), "county centre", sub(" \\(.*", "", VS$placed)),
                      Equipment = if (is.null(VS$equipment_from)) "parser" else VS$equipment_from, check.names = FALSE)
      datatable(d[order(-d$`NOx limit (short tons/yr)`), ], rownames = FALSE, filter = "top",
                options = list(pageLength = 15, scrollX = TRUE, dom = "ftip"))
    })
  }

  # ---- Chen et al. (2026) comparison ---------------------------------------------------------------
  if (!is.null(ch)) {
    chk <- reactive(CRF[[nz(input$ch_crf, "gemm")]]$beta / ch$beta_krewski)
    chd <- reactive(ch$states[[nz(input$ch_mix, "nb")]] * chk())                    # this tool's deaths by state
    output$ch_nox <- renderText({ e <- ch$emis; sprintf("%s vs %s kt", fmt(e$nox_kt[e$run == "chen"], 1), fmt(e$nox_kt[e$run == nz(input$ch_mix, "nb")], 1)) })
    output$ch_nox_sub <- renderText({ e <- ch$emis; sprintf("theirs vs this tool; SO2 %s vs %s kt", fmt(e$so2_kt[e$run == "chen"], 1), fmt(e$so2_kt[e$run == nz(input$ch_mix, "nb")], 1)) })
    output$ch_deaths <- renderText(sprintf("%s vs %s", fmt(ch$chen$pm), fmt(sum(chd()))))
    output$ch_deaths_sub <- renderText(sprintf("theirs (GEMM) vs this tool; they add %s from ozone", fmt(ch$chen$o3)))
    output$ch_cor <- renderText(sprintf("%.2f", cor(ch$states$chen_deaths / sum(ch$states$chen_deaths), chd() / sum(chd()))))
    output$ch_plot <- renderPlot({
      S <- ch$states; a <- 100 * S$chen_deaths / sum(S$chen_deaths); b <- 100 * chd() / sum(chd()); lim <- c(0, max(a, b) * 1.08)
      par(mar = c(4.5, 4.5, 1, 1))
      plot(a, b, pch = 21, bg = "#2166ac", col = "white", cex = 0.7 + sqrt(S$dc_twh) / 2, xlim = lim, ylim = lim, las = 1,
           xlab = "Chen et al. 2026: share of deaths (%)", ylab = "This tool: share of deaths (%)")
      abline(0, 1, lty = 2, col = "grey50"); big <- a > 3 | b > 3
      text(a[big], b[big], S$state[big], pos = 4, cex = 0.8)
    })
    output$ch_tab <- renderTable({
      e <- ch$emis; m <- nz(input$ch_mix, "nb"); k <- chk(); base <- ch$states[[m]]
      dk <- function(crf) fmt(sum(base) * CRF[[crf]]$beta / ch$beta_krewski)
      data.frame(Quantity = c("Generation (TWh)", "NOx (kt)", "SO2 (kt)", "PM2.5 deaths, Krewski", "PM2.5 deaths, GEMM", "PM2.5 deaths, Lepeule", "Ozone deaths"),
                 `Their study` = c(fmt(ch$chen$gen_twh), fmt(e$nox_kt[1], 1), fmt(e$so2_kt[1], 1), "", sprintf("%s (%s-%s)", fmt(ch$chen$pm), ch$chen$pm_ci[1], ch$chen$pm_ci[2]), "",
                                   sprintf("%s (%s-%s)", fmt(ch$chen$o3), ch$chen$o3_ci[1], ch$chen$o3_ci[2])),
                 `This tool` = c(fmt(ch$gen[[m]]), fmt(e$nox_kt[e$run == m], 1), fmt(e$so2_kt[e$run == m], 1), dk("krewski"), dk("gemm"), dk("lepeule"), "not modelled"),
                 check.names = FALSE)
    }, striped = TRUE, spacing = "s", align = "lrr")
    output$ch_state_tab <- renderDT({
      S <- ch$states; d <- chd()
      datatable(data.frame(State = S$name, `Data center load (TWh)` = S$dc_twh, `Their deaths (PM2.5 + ozone)` = sprintf("%s (%s-%s)", S$chen_deaths, S$chen_deaths_lo, S$chen_deaths_hi),
                           `Their share (%)` = round(100 * S$chen_deaths / sum(S$chen_deaths), 1), `This tool: PM2.5 deaths` = signif(d, 2),
                           `This tool: share (%)` = round(100 * d / sum(d), 1), check.names = FALSE),
                rownames = FALSE, options = list(pageLength = 15, dom = "ftp", scrollX = TRUE, order = list(list(3, "desc"))))
    })
  }

  output$qa <- renderText(paste(c(sprintf("Built %s from %s and %s.", app$meta$built, app$meta$egrid, app$meta$isrm), app$meta$qa), collapse = "\n"))

  output$dl <- downloadHandler(
    filename = function() sprintf("load_impacts_%s_%sMW_%s_counties.csv", host()$fips, input$mw, input$scenario),
    content = function(file) { d <- res()$county; if (is.null(d)) d <- res()$totals; utils::write.csv(d, file, row.names = FALSE) })
  output$dl_cells <- downloadHandler(
    filename = function() sprintf("load_impacts_%s_%sMW_%s_gridcells.csv", host()$fips, input$mw, input$scenario),
    content = function(file) {
      d <- cell_values(app, res(), CRF[[input$crf]]$beta)
      if (is.null(d)) d <- res()$totals
      utils::write.csv(d, file, row.names = FALSE)
    })
  # ---- Start here -------------------------------------------------------------------------------------------
  go <- function(id, tab) observeEvent(input[[id]], nav_select("nav", tab))
  go("st_go_explore", "Assess a proposal"); go("st_go_noise", "Noise (experimental)"); go("st_go_va", "Existing facilities"); go("st_go_methods", "Methods and comparisons")
  observeEvent(input$mc_go_hv, { updateSelectInput(session, "ex_ds", selected = "hv"); nav_select("nav", "Existing facilities") })
  # Assess a proposal -> Noise: carry the point, the generators and the cooling load
  observeEvent(input$pl_to_noise, {
    s <- site(); e <- energy(); it_mw <- e$facility_mw / max(nz(input$pue, 1), 1)
    updateRadioButtons(session, "ns_mode", selected = "planned")
    updateNumericInput(session, "ns_lat", value = round(s$lat, 4)); updateNumericInput(session, "ns_lon", value = round(s$lon, 4))
    updateNumericInput(session, "ns_n", value = if (gs_touched()) nz(input$gs_n, gs_auto()) else gs_auto()); updateNumericInput(session, "ns_kw", value = nz(input$gs_kw, 2500))
    updateNumericInput(session, "ns_heat", value = round(it_mw, 1)); nav_select("nav", "Noise (experimental)")
  })
  # Noise: an existing Virginia facility fills the inputs from its permit
  if (!is.null(va)) {
    NV <- va$sites[!is.na(va$sites$engines) & va$sites$engines > 0 & !is.na(va$sites$total_ekw) & is.finite(va$sites$lon) & is.finite(va$sites$lat), ]
    NV <- NV[order(NV$locality, NV$site), ]
    updateSelectizeInput(session, "ns_va", choices = c("Choose a facility" = "", setNames(NV$registration, sprintf("%s, %s (%s engines)", NV$site, NV$locality, fmt(NV$engines)))), server = TRUE)
    observeEvent(list(input$ns_va, input$ns_mode), {
      req(identical(input$ns_mode, "existing"), nzchar(nz(input$ns_va, ""))); v <- NV[match(input$ns_va, NV$registration), ]; req(nrow(v) == 1, !is.na(v$registration))
      updateNumericInput(session, "ns_lat", value = round(v$lat, 4)); updateNumericInput(session, "ns_lon", value = round(v$lon, 4))
      updateNumericInput(session, "ns_n", value = v$engines); updateNumericInput(session, "ns_kw", value = round(v$total_ekw / v$engines))
      updateNumericInput(session, "ns_heat", value = round(v$total_ekw / 1e3 / 1.25, 1))
    }, ignoreInit = TRUE)
  }
  # ---- Existing facilities: open inventories ------------------------------------------------------------------
  if (!is.null(fx)) {
    fx_all <- reactive({ req(input$ex_ds %in% names(fx$licence)); fx$sites[fx$sites$dataset == input$ex_ds, ] })
    fx_sel <- reactive({ d <- fx_all(); d <- d[d$status %in% input$fx_status, ]; m <- nz(input$fx_mix, "nb")
      d$co2_kt <- d[[paste0("co2_kt_", m)]]; d$deaths <- d[[paste0("deaths_", m)]]; d$water_ML <- d[[paste0("water_ML_", m)]]; d })
    output$fx_title <- renderText(input$ex_ds)
    output$fx_intro <- renderUI({ d <- fx_all()
      p(sprintf("%s facilities in the contiguous United States, %s of them with a capacity. For each one with a capacity, the tool estimates a year of electricity and what generating it emits.",
                fmt(nrow(d)), fmt(sum(!is.na(d$mw)))), "It does not know the facility's real electricity use, its backup generators or its cooling water.") })
    output$fx_n <- renderText(fmt(nrow(fx_sel())))
    output$fx_n_sub <- renderText({ d <- fx_sel(); sprintf("%s with a capacity, %s GW in all", fmt(sum(!is.na(d$mw))), sig(sum(d$mw, na.rm = TRUE) / 1e3, 3)) })
    output$fx_co2 <- renderText(sprintf("%s Mt/yr", sig(sum(fx_sel()$co2_kt, na.rm = TRUE) / 1e3, 3)))
    output$fx_twh <- renderText(sprintf("from %s TWh of electricity a year", sig(sum(fx_sel()$twh, na.rm = TRUE), 3)))
    output$fx_deaths <- renderText(sig(sum(fx_sel()$deaths, na.rm = TRUE), 3))
    output$fx_water <- renderText(sprintf("%s GL/yr", sig(sum(fx_sel()$water_ML, na.rm = TRUE) / 1e3, 3)))
    output$fx_map <- renderLeaflet({
      d <- fx_sel(); m <- leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 3)) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |> fitBounds(-124.8, 24.5, -66.9, 49.4)
      if (!nrow(d)) return(m); d <- d[order(-ifelse(is.na(d$mw), 0, d$mw)), ]; col <- c(operating = "#2c3e50", "partly built" = "#e67e22", pipeline = "#c0392b")
      m |> addCircleMarkers(lng = d$lon, lat = d$lat, radius = ifelse(is.na(d$mw), 2, pmax(2, sqrt(d$mw) / 2.2)), stroke = FALSE, fillOpacity = 0.55, fillColor = ifelse(is.na(d$mw), "#999999", col[d$status]),
                            label = sprintf("%s: %s; %s", d$site, ifelse(is.na(d$mw), "no capacity recorded", paste(fmt(d$mw), "MW")), d$status)) |>
        addLegend("bottomright", colors = unname(col), labels = c("Operating", "Partly built", "Announced or under construction"), opacity = 0.7)
    })
    fx_table <- reactive({ d <- fx_sel(); d[order(-ifelse(is.na(d$mw), -1, d$mw)), ] })
    output$fx_tab <- renderDT({ d <- fx_table()
      datatable(data.frame(Facility = d$site, Status = d$status, MW = round(d$mw), `Capacity is` = d$mw_basis, `Grid region` = d$subrgn, `TWh/yr` = signif(d$twh, 3), `CO2, kt/yr` = signif(d$co2_kt, 3),
                           `Deaths/yr` = signif(d$deaths, 2), `Plant water, ML/yr` = signif(d$water_ML, 3), check.names = FALSE),
                rownames = FALSE, selection = "single", options = list(pageLength = 10, scrollX = TRUE, dom = "ftp"))
    })
    observeEvent(input$fx_open, {
      i <- input$fx_tab_rows_selected; req(length(i) == 1); d <- fx_table()[i, ]; req(is.finite(d$lat), is.finite(d$lon))
      handover(c(d$lat, d$lon)); updateRadioButtons(session, "loc_mode", selected = "latlon")
      if (is.finite(d$mw)) { updateRadioButtons(session, "basis", selected = "facility"); updateNumericInput(session, "mw", value = round(d$mw)) }
      nav_select("nav", "Assess a proposal")
    })
    output$fx_note <- renderUI(div(class = "small text-muted", style = "max-width: 1000px",
      p(strong("How to read this. "), sprintf("Electricity is capacity x 8,760 hours x %s, the central load factor of Guidi et al. (2026), with no allowance for losses on the grid.", fx$load_factor),
        "Where a list gives only IT capacity it is multiplied by 1.2; for the OpenStreetMap list, capacity is estimated from floor area and is probably too high.",
        "Emissions, deaths and plant water use this tool's rates for the facility's eGRID region. A capacity is often what was announced or permitted, not what is drawing power, so the totals for announced projects are upper ends.",
        "Lists overlap: do not add them together."),
      p(sprintf("Data: %s. Prepared %s by analysis/03_compare_datasets.R and scripts/17_facilities.R.", fx$licence[[input$ex_ds]], fx$built))))
  }

  observe({ q <- parseQueryString(isolate(session$clientData$url_search)); if (!is.null(q$lng) || !is.null(q$lat)) nav_select("nav", "Assess a proposal") })
  output$st_example <- renderUI({
    i <- match(default_fips, cty$fips); e <- load_energy(300, "it", 1.2, 0.7)
    m <- mixdf[mixdf$subrgn == cty$subrgn[i], ][1, ]; loss <- if (!is.null(m$grid_loss) && is.finite(m$grid_loss)) m$grid_loss else 0.05
    one <- function(b) impact(app, fips = default_fips, twh = e$twh, it_twh = e$it_twh, scenario = "nb", loss = loss, beta = b, wue = 1.8)$totals
    r <- one(CRF$krewski$beta); hi <- one(CRF$lepeule$beta)
    div(class = "alert alert-secondary mt-3", strong("An example. "),
        sprintf("A proposed data center with 300 MW of computing equipment in %s, %s, cooled by evaporating water and supplied by the power plants that respond to new demand, uses about %s TWh of electricity a year.",
                cty$name[i], cty$state[i], sig(r$twh, 2)),
        sprintf("The tool estimates %s tonnes of carbon dioxide a year, %s to %s deaths a year from fine particles depending on the health study, and %s megalitres of water evaporated on site (about %s Olympic swimming pools).",
                fmt(signif(r$co2_t, 2)), sig(r$deaths, 2), sig(hi$deaths, 2), fmt(signif(r$water_site_ML, 2)), fmt(signif(r$water_site_ML / 2.5, 2))),
        "Change any of these on the Assess a proposal page.")
  })

  # ---- Noise (experimental) ------------------------------------------------------------------------------------
  ns <- reactive({
    n <- max(nz(input$ns_n, 0), 0); kw <- max(nz(input$ns_kw, 0), 0); heat <- max(nz(input$ns_heat, 0), 0); bar <- max(nz(input$ns_bar, 0), 0)
    enc <- nz(input$ns_enc, "central"); chl <- nz(input$ns_chl, "central")
    lp7 <- if (enc == "custom") nz(input$ns_lp7, 79) else NOISE_GEN[[enc]]$lp7; lwmw <- if (chl == "custom") nz(input$ns_lwmw, 95) else NOISE_COOL[[chl]]$lw_mw
    units <- min(max(nz(input$ns_units, 100), 1), 100) / 100; fan <- min(max(nz(input$ns_fan, 100), 1), 100) / 100; part <- 10 * log10(units) + 50 * log10(fan)
    gr <- nz(input$ns_ground, "hard"); ground <- if (gr == "mixed") nz(input$ns_G, 50) / 100 else if (gr == "map") { lc <- ns_lc(); if (is.null(lc$prof)) "hard" else lc$mean } else gr
    refl <- if (isTRUE(input$ns_refl)) 3 else 0; tone <- max(nz(input$ns_tone, 0), 0)
    once <- max(min(nz(input$ns_at_once, 1), max(n, 1)), 1); lw1 <- noise_lw_gen(max(kw, 1), lp7); gen <- n > 0 && kw > 0
    s <- data.frame(source = c(sprintf("Generator test (%d engine%s)", once, if (once == 1) "" else "s"), sprintf("Outage: all %s engines", fmt(n)), "Cooling equipment"),
                    lw = c(if (gen) lw1 + 10 * log10(once) else NA, if (gen) lw1 + 10 * log10(n) else NA, if (heat > 0) lwmw + 10 * log10(heat) + part else NA),
                    hs = c(nz(input$ns_hg, 3), nz(input$ns_hg, 3), nz(input$ns_hc, 15)), alpha = unname(NOISE_ALPHA[c("gen", "gen", "cool")]))
    list(s = s, bar = bar, spec = list(noise_spec("gen", enc), noise_spec("gen", enc), noise_spec("cool", chl)), hr = nz(input$ns_hr, 1.5), ground = ground, part = part, refl = refl, tone = tone, add = refl + tone, lp7 = lp7, lwmw = lwmw, lw1 = lw1, n = n, kw = kw, heat = heat, once = once,
         t = sort(c(nz(input$ns_t1, 55), nz(input$ns_t2, 45)), decreasing = TRUE), lat = nz(input$ns_lat, 38.4994), lon = nz(input$ns_lon, -77.9691))
  })
  ns_wall <- reactive(list(on = isTRUE(input$ns_w_on), H = max(nz(input$ns_w_h, 0), 0), dw = c(rep(max(nz(input$ns_w_dg, 15), 1), 2), max(nz(input$ns_w_dc, 30), 1)),
                           d = max(nz(input$ns_w_d, 300), 10)))
  ns_level <- function(x, i, d, wall = ns_wall()) if (i == 4) 10 * log10(rowSums(cbind(10^(ns_level(x, 2, d, wall) / 10), 10^(ns_level(x, 3, d, wall) / 10)), na.rm = TRUE)) else
    noise_lp(x$s$lw[i], d, x$s$hs[i], x$s$alpha[i], x$hr, x$ground, x$spec[[i]]) - x$bar + x$add - (if (wall$on) noise_abar_a(d, x$s$hs[i], x$hr, wall$dw[i], wall$H, x$spec[[i]], x$ground) else 0)
  NS_GRID <- 10^seq(0, log10(20000), length.out = 800)
  ns_reach <- function(x, i, level) {                         # farthest distance at which the level is still reached
    L <- ns_level(x, i, NS_GRID); if (!any(is.finite(L))) return(NA_real_)
    k <- which(L >= level); if (!length(k)) return(0); k <- max(k); if (k == length(NS_GRID)) return(20000)
    NS_GRID[k] + (NS_GRID[k + 1] - NS_GRID[k]) * (L[k] - level) / (L[k] - L[k + 1])
  }
  ns_d <- reactive({ x <- ns(); sapply(x$t, function(L) sapply(1:4, function(i) ns_reach(x, i, L))) })      # 4 sources x 2 levels
  # terrain: elevation profiles in 36 directions, fetched when the site moves; NULL prof means flat ground
  ns_pt <- debounce(reactive(c(nz(input$ns_lon, -77.9691), nz(input$ns_lat, 38.4994))), 700)
  NS_TH <- (0:35) * 2 * pi / 36
  ns_dem <- reactive({
    if (!isTRUE(input$ns_terrain)) return(list(off = TRUE))
    p <- ns_pt(); req(all(is.finite(p)))
    tryCatch(list(prof = terrain_profiles(dem_fetch(p[1], p[2]), p[1], p[2])), error = function(e) list(fail = conditionMessage(e)))
  })
  ns_lc <- reactive({                                         # land cover: ground factor by direction, and its mean within 2 km for the flat-ground figures
    if (!identical(input$ns_ground, "map")) return(list(off = TRUE))
    p <- ns_pt(); req(all(is.finite(p)))
    tryCatch({ lc <- landcover_fetch(p[1], p[2]); pr <- landcover_profiles(lc, p[1], p[2]); near <- which(TERRAIN_D == 2000)
      cls <- landcover_at(lc, p[1] + outer(sin(NS_TH), TERRAIN_D[seq_len(near)]) / (111320 * cos(p[2] * pi / 180)), p[2] + outer(cos(NS_TH), TERRAIN_D[seq_len(near)]) / 111320, "code")
      list(prof = pr, mean = mean(pr$G[, near]), cls = sort(table(NLCD_CLASS$label[match(cls, NLCD_CLASS$code)]), decreasing = TRUE)) },
      error = function(e) list(fail = conditionMessage(e)))
  })
  ns_tl <- reactive({ x <- ns(); D <- ns_dem(); if (is.null(D$prof)) return(NULL)
    lapply(1:3, function(i) terrain_loss(D$prof, x$s$hs[i], x$hr, x$spec[[i]], x$ground, max(nz(input$ns_tmargin, 3), 0))) })
  ns_dir_on <- reactive(!is.null(ns_tl()) || !is.null(ns_lc()$prof))
  ns_ldir <- function(x, k) {                                 # levels along direction k, sources 1-4: flat-ground level, less terrain, with that direction's ground
    tl <- ns_tl(); G <- ns_lc()$prof$G
    L <- lapply(1:3, function(i) ns_level(x, i, TERRAIN_D) - (if (is.null(tl)) 0 else tl[[i]][k, ]) +
                  (if (is.null(G) || !is.numeric(x$ground)) 0 else noise_ground(TERRAIN_D, x$s$hs[i], x$hr, G[k, ], x$spec[[i]]) - noise_ground(TERRAIN_D, x$s$hs[i], x$hr, x$ground, x$spec[[i]])))
    c(L, list(10 * log10(rowSums(cbind(10^(L[[2]] / 10), 10^(L[[3]] / 10)), na.rm = TRUE)))) }
  ns_dd <- reactive({                                         # reach by direction: 4 sources x 2 levels x 36, or NULL when nothing varies by direction
    if (!ns_dir_on()) return(NULL); x <- ns(); d <- TERRAIN_D; flat <- ns_d(); nd <- length(NS_TH); out <- array(NA_real_, c(4, 2, nd))
    for (k in seq_len(nd)) { L <- ns_ldir(x, k)
      for (i in 1:4) for (j in 1:2) { f <- flat[i, j]; if (is.na(f)) next
        if (f < d[1]) { out[i, j, k] <- f; next }
        hit <- which(L[[i]] >= x$t[j])
        out[i, j, k] <- if (!length(hit)) d[1] else if (max(hit) == length(d)) max(f, d[length(d)]) else { h <- max(hit); a <- L[[i]][h]; b <- L[[i]][h + 1]
          d[h] + (d[h + 1] - d[h]) * (if (is.finite(b) && a > b) (a - x$t[j]) / (a - b) else 0) } } }
    out
  })
  ns_rng <- function(i, j) { dd <- ns_dd(); if (is.null(dd)) return(ns_d()[i, j]); range(dd[i, j, ]) }
  rng_txt <- function(v) if (length(v) < 2 || anyNA(v) || dist_txt(v[1]) == dist_txt(v[2])) dist_txt(v[1]) else sprintf("%s to %s", dist_txt(v[1]), dist_txt(v[2]))
  output$ns_terrain_note <- renderUI({
    D <- ns_dem(); G <- ns_lc(); src <- as.integer(nz(input$ns_src, 3)); dd <- ns_dd(); f <- ns_d()[src, 2]
    tagList(
      if (isTRUE(D$off)) helpText("Terrain is switched off: flat ground.")
      else if (!is.null(D$fail)) div(class = "alert alert-warning py-1 small mb-1", "The elevation server did not answer, so the ground is taken as flat.")
      else helpText(sprintf("Elevation: the site is at %s m; within 5 km the ground runs from %s to %s m.%s Elevation data: Terrain Tiles (Mapzen, AWS Open Data; USGS 3DEP in the United States).",
                            fmt(D$prof$z0), fmt(min(D$prof$g)), fmt(max(D$prof$g)),
                            if (!is.null(dd) && is.finite(f) && is.null(G$prof)) sprintf(" For the source shown, terrain shortens the outer shape in %d of 36 directions.", sum(dd[src, 2, ] < 0.97 * f)) else "")),
      if (!is.null(G$fail)) div(class = "alert alert-warning py-1 small mb-1", "The land-cover server did not answer, so the ground is taken as hard.")
      else if (!is.null(G$prof)) helpText(sprintf("Land cover within 2 km: %s. Averaged along each direction, %d%% of the ground counts as soft (from %d%% to %d%% by direction). Land cover: USGS NLCD 2021.",
                                                  paste(sprintf("%s %d%%", tolower(names(G$cls)[1:min(4, length(G$cls))]), round(100 * as.numeric(G$cls)[1:min(4, length(G$cls))] / sum(G$cls))), collapse = ", "),
                                                  round(100 * G$mean), round(100 * min(G$prof$G[, which(TERRAIN_D == 2000)])), round(100 * max(G$prof$G[, which(TERRAIN_D == 2000)])))))
  })
  dist_txt <- function(d) ifelse(is.na(d), "-", ifelse(d <= 1, "not reached", ifelse(d >= 20000, "over 20 km", ifelse(d >= 1000, sprintf("%.1f km", d / 1000), sprintf("%s m", fmt(signif(d, 2)))))))
  output$ns_boxes <- renderUI({
    x <- ns(); d <- ns_d(); vary <- if (is.null(ns_dd())) "" else ", by direction"
    layout_columns(fill = FALSE, col_widths = breakpoints(sm = c(12, 12, 12), lg = c(4, 4, 4)),
      value_box("Cooling, all the time", rng_txt(ns_rng(3, 1)), sprintf("to fall to %g dB(A)%s; %s for %g", x$t[1], vary, rng_txt(ns_rng(3, 2)), x$t[2]), theme = "primary"),
      value_box(sprintf("Generator test, %d engine%s", x$once, if (x$once == 1) "" else "s"), rng_txt(ns_rng(1, 1)), sprintf("to fall to %g dB(A)%s; %s for %g", x$t[1], vary, rng_txt(ns_rng(1, 2)), x$t[2]), theme = "secondary"),
      value_box("Outage, every engine", rng_txt(ns_rng(2, 1)), sprintf("to fall to %g dB(A)%s; %s for %g", x$t[1], vary, rng_txt(ns_rng(2, 2)), x$t[2]), theme = "danger"))
  })
  output$ns_tab <- renderTable({
    x <- ns(); d <- ns_d(); lab <- c(x$s$source, "Outage and cooling together")
    ppl <- function(r) vapply(r, function(v) if (is.na(v)) NA_real_ else if (v >= 20000) NA_real_ else if (!is.null(bgp)) noise_people_bg(bgp, x$lon, x$lat, v) else noise_people(app, x$lon, x$lat, v), 0)
    lv <- function(i, dd) { v <- ns_level(x, i, dd); if (is.finite(v)) sprintf("%.0f", v) else "-" }
    out <- data.frame(Source = lab, `Sound power, dB(A)` = c(ifelse(is.na(x$s$lw), "-", sprintf("%.0f", x$s$lw)), "-"),
               `At 100 m` = sapply(1:4, lv, 100), `At 500 m` = sapply(1:4, lv, 500), `At 1 km` = sapply(1:4, lv, 1000), check.names = FALSE)
    dd <- ns_dd(); th <- NS_TH
    for (j in 1:2) { out[[sprintf("Distance to %g dB(A)", x$t[j])]] <- if (is.null(dd)) dist_txt(d[, j]) else vapply(1:4, function(i) rng_txt(ns_rng(i, j)), "")
      p <- if (is.null(dd) || is.null(bgp)) ppl(if (is.null(dd)) d[, j] else apply(dd[, j, , drop = FALSE], 1, max)) else vapply(1:4, function(i) { r <- dd[i, j, ]; if (anyNA(r)) NA_real_ else if (max(r) >= 20000) NA_real_ else if (max(r) - min(r) < 0.02 * max(r)) noise_people_bg(bgp, x$lon, x$lat, max(r)) else { v <- noise_people_bg_dir(bgp, x$lon, x$lat, th, r); if (v > 0) v else noise_people_bg(bgp, x$lon, x$lat, max(r)) * mean(r^2) / max(r)^2 } }, 0); out[[sprintf("People inside (rough), %g", x$t[j])]] <- ifelse(is.na(p), "-", fmt(signif(p, 2))) }
    out
  }, striped = TRUE, spacing = "s", align = "lrrrrrrrr")
  output$ns_plot <- renderPlot({
    x <- ns(); dd <- 10^seq(1, 4, length.out = 200); col <- c("#7a7a7a", "#b2182b", "#2166ac", "#000000"); lab <- c(x$s$source, "Outage and cooling together")
    L <- sapply(1:4, function(i) ns_level(x, i, dd)); L[!is.finite(L)] <- NA; req(any(is.finite(L)))
    par(mar = c(4.2, 4.4, 1, 1)); plot(NA, xlim = c(10, 10000), ylim = c(20, max(90, max(L, na.rm = TRUE))), log = "x", xlab = "Distance from the equipment (m)", ylab = "Sound level, dB(A)", las = 1, xaxt = "n")
    axis(1, at = c(10, 30, 100, 300, 1000, 3000, 10000), labels = c("10", "30", "100", "300", "1 km", "3 km", "10 km")); grid(nx = NA, ny = NULL, col = "grey90", lty = 1); abline(v = c(10, 30, 100, 300, 1000, 3000, 10000), col = "grey90")
    for (i in 1:4) if (any(is.finite(L[, i]))) lines(dd, L[, i], col = col[i], lwd = if (i == 4) 1.5 else 2.5, lty = if (i == 4) 3 else 1)
    i0 <- as.integer(nz(input$ns_src, 3))
    if (ns_dir_on()) { M <- sapply(seq_along(NS_TH), function(k) ns_ldir(x, k)[[i0]]); lo <- apply(M, 1, min); hi <- apply(M, 1, max); ok <- is.finite(lo) & is.finite(hi)
      if (any(ok)) polygon(c(TERRAIN_D[ok], rev(TERRAIN_D[ok])), c(lo[ok], rev(hi[ok])), col = adjustcolor(col[i0], 0.2), border = NA) }
    abline(h = x$t, lty = 2); text(10, x$t, sprintf("%g dB(A)", x$t), adj = c(0, -0.4), cex = 0.85)
    k <- which(colSums(is.finite(L)) > 0); legend("topright", lab[k], col = col[k], lwd = ifelse(k == 4, 1.5, 2.5), lty = ifelse(k == 4, 3, 1), bty = "n")
  }, res = 96)
  output$ns_map <- renderLeaflet(leaflet() |> addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-77.9691, 38.4994, 13))
  ns_ready <- reactiveVal(FALSE)
  observeEvent(input$ns_map_bounds, ns_ready(TRUE), once = TRUE)
  observeEvent(input$ns_map_click, { updateNumericInput(session, "ns_lat", value = round(input$ns_map_click$lat, 4)); updateNumericInput(session, "ns_lon", value = round(input$ns_map_click$lng, 4)) })
  observe({
    req(ns_ready(), input$ns_src); x <- ns(); d <- ns_d()[as.integer(input$ns_src), ]; req(is.finite(x$lat), is.finite(x$lon)); dd <- ns_dd()
    p <- leafletProxy("ns_map") |> clearGroup("ns")
    if (!is.null(dd)) { th <- NS_TH; r2 <- dd[as.integer(input$ns_src), , ]
      for (j in 2:1) if (all(is.finite(r2[j, ])) && max(r2[j, ]) > 1) { r <- pmin(pmax(r2[j, ], 1), 20000)
        p <- p |> addPolygons(lng = x$lon + r * sin(th) / (111320 * cos(x$lat * pi / 180)), lat = x$lat + r * cos(th) / 111320, group = "ns", color = if (j == 1) "#a8202f" else "#f59e72", weight = 1.5,
                              fillColor = if (j == 1) "#a8202f" else "#f59e72", fillOpacity = if (j == 1) 0.25 else 0.15, label = sprintf("%g dB(A): %s", x$t[j], rng_txt(range(r2[j, ])))) }
      d <- apply(r2, 1, max) }
    else for (j in 2:1) if (is.finite(d[j]) && d[j] > 1) p <- p |> addCircles(lng = x$lon, lat = x$lat, radius = min(d[j], 20000), group = "ns", color = if (j == 1) "#a8202f" else "#f59e72", weight = 1.5,
                                                                         fillColor = if (j == 1) "#a8202f" else "#f59e72", fillOpacity = if (j == 1) 0.25 else 0.15, label = sprintf("%g dB(A): %s", x$t[j], dist_txt(d[j])))
    p <- p |> addCircleMarkers(lng = x$lon, lat = x$lat, radius = 5, group = "ns", color = "#111", weight = 1, fillColor = "#111", fillOpacity = 1)
    r <- max(c(d[is.finite(d)], 300)); r <- min(r, 20000) * 1.15; dy <- r / 111320; dx <- dy / cos(x$lat * pi / 180)
    p |> fitBounds(x$lon - dx, x$lat - dy, x$lon + dx, x$lat + dy)
  })
  ns_wres <- reactive({
    x <- ns(); w <- ns_wall(); d <- w$d; off <- modifyList(w, list(on = FALSE)); on <- modifyList(w, list(on = TRUE)); HH <- seq(0.25, 40, 0.25)
    cut <- function(r, H) if (is.na(r[[2]])) noise_abar(d, r[[3]], x$hr, r[[4]], H, NOISE_FREQ[["hum"]], x$ground) else noise_abar_a(d, r[[3]], x$hr, r[[4]], H, x$spec[[r[[2]]]], x$ground)
    need <- function(r, target) { k <- which(cut(r, HH) >= target); if (length(k)) HH[k[1]] else NA }
    rows <- list(list("Generators, dB(A)", 2, x$s$hs[2], w$dw[2]), list("Cooling, dB(A)", 3, x$s$hs[3], w$dw[3]), list("Low-frequency hum from engines (63 Hz band)", NA, x$s$hs[2], w$dw[2]))
    do.call(rbind, lapply(rows, function(r) data.frame(what = r[[1]], sees = w$H < r[[3]] + (x$hr - r[[3]]) * r[[4]] / d, cut = cut(r, w$H),
                 before = if (is.na(r[[2]])) NA else ns_level(x, r[[2]], d, off), after = if (is.na(r[[2]])) NA else ns_level(x, r[[2]], d, on),
                 h5 = need(r, 5), h10 = need(r, 10), h15 = need(r, 15), m = noise_wall_density_bands(d, r[[3]], x$hr, r[[4]], w$H), hs = r[[3]], dw = r[[4]], src = if (is.na(r[[2]])) 0 else r[[2]])))
  })
  output$ns_w_tab <- renderTable({
    r <- ns_wres(); w <- ns_wall(); hh <- function(v) ifelse(is.na(v), "over 40 m", sprintf("%g m", v)); lv <- function(v) ifelse(is.finite(v), sprintf("%.0f", v), "-")
    out <- data.frame(Source = r$what, `Wall blocks the view?` = ifelse(r$sees, "No", "Yes"), `Reduction, dB` = sprintf("%.0f", r$cut),
               a = lv(r$before), b = lv(r$after), `Height for 5 dB` = hh(r$h5), `10 dB` = hh(r$h10), `15 dB` = hh(r$h15), check.names = FALSE)
    names(out)[4:5] <- c(sprintf("dB(A) at %s m, no wall", fmt(w$d)), "With the wall"); out
  }, striped = TRUE, spacing = "s", align = "llrrrrrr")
  output$ns_w_note <- renderUI({
    r <- ns_wres(); w <- ns_wall(); m <- max(r$m)
    th <- paste(sprintf("%s %s mm", sub(" \\(.*", "", names(WALL_MATERIAL)), fmt(pmax(ceiling(m / WALL_MATERIAL * 1000), 1))), collapse = ", ")
    helpText(sprintf("Generator levels are for every engine running. The same wall is %g m from the engines (at %g m high) and %g m from the cooling equipment (at %g m high): a ground-level wall does little for rooftop equipment unless it is taller than the roof or stands on it.",
                     w$dw[1], r$hs[1], w$dw[3], r$hs[2]),
             "The dB(A) rows apply the wall in each of eight octave bands of a published spectrum for that kind of equipment and add the bands up again; the last row is the 63 Hz band alone, which is what carries as a hum.",
             sprintf("Thickness: for this wall to be limited by sound going over it and not through it in every band, it needs about %s kg/m2 with no gaps (%s). Thicker than that adds nothing; structure and wind loading, not acoustics, usually set the real thickness.", fmt(signif(m, 2)), th),
             "Heights are the lowest wall, at the distances entered, that gives that reduction at the listener distance. A reduction of 5 dB is clearly noticeable, 10 dB sounds about half as loud.")
  })
  output$ns_w_plot <- renderPlot({
    x <- ns(); w <- ns_wall(); r <- ns_wres(); H <- seq(0, 25, 0.25); col <- c("#b2182b", "#2166ac", "#7a7a7a")
    par(mar = c(4.2, 4.4, 1, 1)); plot(NA, xlim = c(0, 25), ylim = c(0, 21), xlab = "Wall height (m)", ylab = sprintf("Reduction at %s m (dB)", fmt(w$d)), las = 1); grid(col = "grey90", lty = 1)
    for (i in 1:3) lines(H, if (r$src[i] == 0) noise_abar(w$d, r$hs[i], x$hr, r$dw[i], H, NOISE_FREQ[["hum"]], x$ground) else noise_abar_a(w$d, r$hs[i], x$hr, r$dw[i], H, x$spec[[r$src[i]]], x$ground), col = col[i], lwd = 2.5, lty = if (i == 3) 2 else 1)
    abline(v = w$H, lty = 3); legend("topleft", r$what, col = col, lwd = 2.5, lty = c(1, 1, 2), bty = "n", cex = 0.9)
  }, res = 96)
  output$ns_worked <- renderUI({
    x <- ns(); i <- if (x$heat > 0) 3 else 2; req(is.finite(x$s$lw[i])); d <- 500; hs <- x$s$hs[i]; a <- x$s$alpha[i]
    adiv <- 20 * log10(d) + 11; hard <- !identical(x$ground, "soft")
    agr <- if (hard) 0 else max(0, 4.8 - (2 * (hs + x$hr) / 2 / d) * (17 + 300 / d)); dom <- if (hard) noise_ground(d, hs, x$hr, x$ground, x$spec[[i]]) else 10 * log10(1 + (d^2 + (hs - x$hr)^2) / (d^2 + (hs + x$hr)^2))
    g <- if (x$n > 0 && x$kw > 0) p(HTML(sprintf("One engine: %g dB(A) at 7 m + 16.9 + 8 %s %.1f (rating %s kW) = <b>%.1f dB(A)</b> of sound power. In a test with %d running: %.1f. With all %s running: %.1f.",
                 x$lp7, if (x$kw >= 2500) "+" else "&minus;", abs(10 * log10(max(x$kw, 1) / 2500)), fmt(x$kw), x$lw1, x$once, x$s$lw[1], fmt(x$n), x$s$lw[2])))
    cc <- if (x$heat > 0) p(HTML(sprintf("Cooling: %g dB(A) per MW + 10 log<sub>10</sub>(%g MW) = %g + %.1f%s = <b>%.1f dB(A)</b> of sound power.", x$lwmw, x$heat, x$lwmw, 10 * log10(x$heat), if (x$part < 0) sprintf(" &minus; %.1f (units and fan speed)", -x$part) else "", x$s$lw[3])))
    tagList(g, cc, p(HTML(sprintf("%s at 500 m: %.1f %+.1f (%s) &minus; %.1f (spreading) &minus; %.1f (air) &minus; %.1f (ground absorption) &minus; %g (walls) + %g (wall behind) + %g (penalty) = <b>%.0f dB(A)</b>.",
                                  c("", "Every engine", "Cooling")[i], x$s$lw[i], dom, if (is.numeric(x$ground)) "ground, reflection less absorption over the octave bands" else "ground reflection",
                                  adiv, a * d, agr, x$bar, x$refl, x$tone, x$s$lw[i] + dom - adiv - a * d - agr - x$bar + x$add))))
  })

}

shinyApp(ui, server)
