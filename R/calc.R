# =============================================================================
# calc.R  --  the arithmetic behind the app, kept free of Shiny so it can be
#             tested on its own (tests/test_calc.R)
# =============================================================================
# Everything in data/app_data.rds is stored per TWh/yr generated (grid mixes) or
# per tonne/yr emitted (on-site power), so a result is a rescaling.

#' GEMM (Burnett et al. 2018, PNAS 115:9592) for non-communicable disease and lower respiratory infection deaths at
#' ages 25+, with the Chinese cohort: log RR(z) = theta log(1 + z/alpha) / (1 + exp(-(z - mu)/nu)), z = max(0, C - 2.4).
#' The tool's increments are small, so GEMM is used through its slope at a baseline concentration c0 (default 8 ug/m3,
#' roughly the US population-weighted annual mean), and scaled by the share of all deaths that are NCD + LRI at ages
#' 25+ (about 0.87 in the US: injuries are about 9% of deaths and deaths under 25 about 2%), because the tool's
#' baseline mortality is all-cause at all ages. Chen et al. (2026, ERL 21 214046) use the full GEMM with age-specific
#' rates; the slope is steeper at lower baseline concentrations, so this single value is an approximation.
gemm_beta <- function(c0 = 8, theta = 0.1430, alpha = 1.6, mu = 15.5, nu = 36.8, cf = 2.4, ncd_lri_share = 0.87) {
  z <- max(c0 - cf, 0); w <- 1 / (1 + exp(-(z - mu) / nu))
  ncd_lri_share * theta * (w / (alpha + z) + log(1 + z / alpha) * w * (1 - w) / nu)
}
CRF <- list(
  krewski = list(label = "Krewski et al. 2009 (ACS): RR 1.06 per 10 ug/m3", beta = log(1.06) / 10),
  orellano = list(label = "Orellano et al. 2024 (WHO meta-analysis): RR 1.095 per 10 ug/m3", beta = log(1.095) / 10),
  lepeule = list(label = "Lepeule et al. 2012 (Six Cities): RR 1.14 per 10 ug/m3", beta = log(1.14) / 10),
  gemm    = list(label = "GEMM, Burnett et al. 2018 (as Chen et al. 2026): slope at 8 ug/m3, about RR 1.09 per 10 ug/m3", beta = gemm_beta()))

#' The ISRM's chemistry is that of 2005. As SO2 and NOx have fallen since, a tonne of NOx forms less particulate and
#' a tonne of SO2 more. Factors for 2012 relative to 2005 from Holt et al. 2015 (Environ. Sci. Technol. 49:4834), as
#' applied to the ISRM by Thakrar et al. 2024 and Bekbulat et al. 2025 (who extend the trend to 2019). Primary PM2.5 is unchanged.
CHEM_2012 <- c(pm25 = 1, so2 = 1.23, nox = 0.71)

PRESETS <- list(
  dc_evap  = list(label = "Data center, evaporative cooling", basis = "it", pue = 1.20, lf = 0.70, wue = 1.8),
  dc_dry   = list(label = "Data center, air or closed-loop cooling", basis = "it", pue = 1.35, lf = 0.70, wue = 0.2),
  industry = list(label = "Industrial load", basis = "facility", pue = 1, lf = 0.85, wue = 0),
  ev       = list(label = "EV charging hub", basis = "facility", pue = 1, lf = 0.15, wue = 0),
  custom   = list(label = "Custom", basis = "facility", pue = 1, lf = 1, wue = 0))

# kg per MWh generated and litres per MWh; illustrative, to be replaced by permit values.
ONSITE <- list(
  cc_scr = list(label = "Combined cycle, SCR, wet cooling", co2 = 370, nox = 0.03, so2 = 0.002, pm25 = 0.02, water = 750),
  sc_scr = list(label = "Simple-cycle turbines, SCR",       co2 = 530, nox = 0.04, so2 = 0.003, pm25 = 0.03, water = 0),
  sc_dln = list(label = "Simple-cycle turbines, no SCR",    co2 = 530, nox = 0.15, so2 = 0.003, pm25 = 0.03, water = 0))

# Backup diesel generators, kg per MWh of generator output (= g/kWh).
# NOx and PM2.5: EPA limits for engines of 560 kW and over. Tier 2 (40 CFR 89.112): NMHC+NOx 6.4, PM 0.20; the
# whole NMHC+NOx limit is counted as NOx, an upper bound. Tier 4 final generator sets (40 CFR 1039.101): NOx 0.67,
# PM 0.03. Engines used only for emergencies are exempt from Tier 4, so most backup units are Tier 2.
# SO2: ultra-low-sulfur diesel (15 ppm) with AP-42 section 3.4's factor, 8.09e-3 x S(%) lb/hp-hr -> 0.007.
# CO2: AP-42 3.4 average fuel use, 7,000 Btu/hp-hr (9.39 MMBtu/MWh), x 73.96 kg CO2/MMBtu for distillate -> about 700.
GENSETS <- list(
  tier2 = list(label = "EPA Tier 2 (typical for emergency backup)", nox = 6.4, pm25 = 0.20, so2 = 0.007, co2 = 700),
  tier4 = list(label = "EPA Tier 4 final (generator sets)",          nox = 0.67, pm25 = 0.03, so2 = 0.007, co2 = 700))

SCENARIOS <- c("Grid: the plants that respond to new load" = "nb", "Grid: average of all plants" = "avg",
               "Grid: a mix you set yourself" = "custom",
               "On-site gas generation" = "onsite", "Carbon-free power matched every hour" = "clean")
GRID_SCENARIOS <- c("nb", "avg", "custom")
FUEL_LABELS <- c(coal = "Coal", gas = "Gas", oil = "Oil", biomass = "Biomass", otherfossil = "Other fossil", nuclear = "Nuclear",
                 hydro = "Hydro", wind = "Wind", solar = "Solar", geothermal = "Geothermal")

# Plain-language notes on each supply option, shown in the app.
OPTION_INFO <- list(
  nb = list(
    what = "The load is served by the regional grid, and the extra electricity comes from the plants that ramp up and down with demand: mostly gas and coal. Nuclear, wind, solar and hydro are left out because they run whenever they can, whatever the load. This is EPA eGRID's 'non-baseload' mix.",
    use = "Use it to ask what a NEW load adds. EPA suggests non-baseload rates for rough estimates of the emissions change when electricity use changes.",
    caveat = "It is an annual regional approximation, not a dispatch model. It ignores which hours the load runs, power traded between regions, and any new plants built because of the load."),
  avg = list(
    what = "The load is served by the regional grid and takes a proportional share of every plant in the region, clean and dirty alike, according to how much each generated in the data year.",
    use = "Use it for footprints and inventories (for example location-based Scope 2). EPA recommends these total-output rates for that purpose.",
    caveat = "It understates what a new load adds when the region has a lot of nuclear, hydro, wind or solar, because that output would have been produced anyway."),
  custom = list(
    what = "The load is served by the regional grid, with fuel shares you choose. The sliders start at the region's current mix (the same as 'average of all plants'), so you can ask what happens if the grid gets cleaner or dirtier: more wind and solar, a coal retirement, more gas.",
    use = "Use it for what-if questions about a different or future grid. Each fuel is represented by the region's existing plants of that fuel, in their current proportions.",
    caveat = "Moving a slider changes how much each fuel supplies, not which plants within that fuel or where they are. New plants would not sit where today's do, and new gas plants are cleaner than the existing fleet. Mapped by county only."),
  onsite = list(
    what = "The facility generates its own power on site with gas turbines or engines, as some large data centers now do. Emissions are released in the host county, at the rates you enter.",
    use = "Use it for behind-the-meter gas plants, with the emission rates from the air permit.",
    caveat = "No downwind map; totals and who is exposed only. The default rates are illustrative. Backup diesel generators are separate: add them below, with any supply option."),
  clean = list(
    what = "Every hour of the load is matched by new carbon-free generation (wind, solar, storage, nuclear), so there are no operational emissions and no power-plant water use.",
    use = "Use it as the best case, or to see what on-site water use alone amounts to.",
    caveat = "Annual renewable certificates or power purchase agreements that are not matched hour by hour do not achieve this. Use the carbon-free share slider on the grid options for partial matching."))

# The InMAP grid's projection (Lambert conformal conic on a sphere).
LCC_PROJ <- "+proj=lcc +lat_1=33 +lat_2=45 +lat_0=40 +lon_0=-97 +a=6370997 +b=6370997 +units=m +no_defs"

#' Index of the model grid cell that contains a longitude/latitude, or NA outside the grid.
locate_cell <- function(app, lon, lat) {
  if (is.null(app$cells$W)) return(NA_integer_)
  xy <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), LCC_PROJ))
  i <- which(app$cells$W <= xy[1] & xy[1] < app$cells$E & app$cells$S <= xy[2] & xy[2] < app$cells$N)
  if (length(i)) i[1] else NA_integer_
}

#' Annual electricity at the meter.
#' @param basis "it": mw is IT/process load and is multiplied by PUE; "facility": mw is the whole site.
load_energy <- function(mw, basis = "it", pue = 1, load_factor = 1) {
  stopifnot(mw >= 0, pue >= 1, load_factor >= 0, load_factor <= 1)
  fac <- if (basis == "it") mw * pue else mw
  list(facility_mw = fac, twh = fac * load_factor * 8760 / 1e6, it_twh = fac * load_factor * 8760 / 1e6 / pue)
}

#' Split a release at height h (m) between the SR layers that bracket it.
layer_weights <- function(h, mids) {
  w <- numeric(length(mids))
  if (h <= mids[1]) { w[1] <- 1; return(w) }
  if (h >= mids[length(mids)]) { w[length(mids)] <- 1; return(w) }
  i <- max(which(mids <= h)); up <- (h - mids[i]) / (mids[i + 1] - mids[i])
  w[i] <- 1 - up; w[i + 1] <- up; w
}

#' The region's current fuel shares (by plant fuel category), the starting point for a custom mix.
default_shares <- function(app, subrgn) {
  mx <- as.data.frame(app$mix); r <- mx[mx$subrgn == subrgn & grepl("^f", mx$mix), ]
  s <- setNames(r$cat_share, sub("^f", "", r$mix)); s <- s[intersect(names(FUEL_LABELS), names(s))]
  s / sum(s)
}

#' Emission and water rates per MWh, and the weights on the stored fields, for a grid scenario.
grid_mix <- function(app, subrgn, scenario, shares = NULL) {
  mx <- as.data.frame(app$mix); rate_cols <- c("co2_kg_mwh", "nox_kg_mwh", "so2_kg_mwh", "pm25_kg_mwh", "wcons_l_mwh", "wwith_l_mwh")
  if (scenario %in% c("avg", "nb")) {
    m <- mx[mx$subrgn == subrgn & mx$mix == scenario, ]; stopifnot(nrow(m) == 1)
    return(list(rates = as.list(m[rate_cols]), w = setNames(1, paste(subrgn, scenario, sep = "_"))))
  }
  d <- default_shares(app, subrgn)
  if (is.null(shares)) shares <- d
  s <- setNames(numeric(length(d)), names(d)); ok <- intersect(names(shares), names(d)); s[ok] <- pmax(unlist(shares[ok]), 0)
  if (sum(s) <= 0) s <- d
  s <- s / sum(s)
  r <- mx[mx$subrgn == subrgn & mx$mix %in% paste0("f", names(s)), ]; r <- r[match(paste0("f", names(s)), r$mix), ]
  rates <- lapply(setNames(rate_cols, rate_cols), function(cn) if (all(is.na(r[[cn]]))) NA_real_ else sum(s * ifelse(is.na(r[[cn]]), 0, r[[cn]])))
  w <- setNames(s, paste(subrgn, r$mix, sep = "_")); w <- w[names(w) %in% colnames(app$K) & w > 0]   # fuels without emissions have no field
  list(rates = rates, w = w, shares = s)
}

#' Impacts of one load under one electricity scenario.
#' @param site_cell for on-site generation: index of the grid cell holding the site (see locate_cell)
#' @param shares for scenario "custom": named fuel shares (see default_shares); NULL uses the region's current mix.
#' @return list with totals (one-row data.frame), county (data.frame or NULL), groups (named vector or NULL), w (field weights)
#' @param gensets backup diesel generators: list(n, kw, hours, load (0-1), rates = one of GENSETS, height_m), or NULL.
#'   Their emissions are released in the site's cell and added to every scenario; reported separately as genset_*.
impact <- function(app, fips, twh, ..., beta = CRF$krewski$beta, site_cell = NULL, gensets = NULL) {
  r <- impact_supply(app, fips, twh, ..., beta = beta, site_cell = site_cell)
  z <- r$totals; z$genset_mwh <- 0; z$genset_co2_t <- 0; z$genset_nox_t <- 0; z$genset_pm25_t <- 0; z$genset_so2_t <- 0; z$genset_deaths <- 0
  if (!is.null(gensets) && gensets$n > 0 && gensets$kw > 0 && gensets$hours > 0) {
    mwh <- gensets$n * gensets$kw * gensets$hours * gensets$load / 1e3
    q <- gensets$rates; t <- c(pm25 = q$pm25, so2 = q$so2, nox = q$nox) * mwh / 1e3      # kg/MWh x MWh -> tonnes
    ls <- local_source(app, t, gensets$height_m, site_cell, match(fips, app$counties$fips), beta)
    z$genset_mwh <- mwh; z$genset_co2_t <- q$co2 * mwh / 1e3
    z$genset_nox_t <- t[["nox"]]; z$genset_pm25_t <- t[["pm25"]]; z$genset_so2_t <- t[["so2"]]; z$genset_deaths <- ls$deaths
    z$co2_t <- z$co2_t + z$genset_co2_t; z$nox_t <- z$nox_t + t[["nox"]]; z$so2_t <- z$so2_t + t[["so2"]]; z$pm25_t <- z$pm25_t + t[["pm25"]]
    z$deaths <- z$deaths + ls$deaths; z$pw_ugm3 <- z$pw_ugm3 + ls$e / sum(app$counties$pop)
    r$ses <- add_ses(r$ses, ls$ses)
  }
  r$totals <- z; r
}

#' The electricity supply alone (no backup generators); see impact().
impact_supply <- function(app, fips, twh, it_twh = twh, scenario = "nb", subrgn = NULL, loss = 0.05, clean_share = 0,
                   beta = CRF$krewski$beta, wue = 0, onsite = ONSITE$sc_scr, onsite_height = 60, shares = NULL, site_cell = NULL) {
  stopifnot(fips %in% app$counties$fips, loss >= 0, loss < 1, clean_share >= 0, clean_share <= 1)
  i <- match(fips, app$counties$fips)
  if (is.null(subrgn) || !nzchar(subrgn)) subrgn <- app$counties$subrgn[i]
  water_site <- wue * it_twh * 1e9 / 1e6                      # L/kWh x kWh -> megalitres
  z <- data.frame(scenario = scenario, subrgn = subrgn, col = NA_character_, twh = twh, gen_twh = 0, co2_t = 0, nox_t = 0, so2_t = 0, pm25_t = 0,
                  deaths = 0, pw_ugm3 = 0, water_site_ML = water_site, water_gen_cons_ML = 0, water_gen_with_ML = NA_real_,
                  deaths_host_county = NA_real_, deaths_host_state = NA_real_)
  if (scenario == "clean" || twh == 0) return(list(totals = z, county = NULL, groups = NULL, w = NULL))
  pop_total <- sum(app$counties$pop)
  if (scenario == "onsite") {
    mwh <- twh * 1e6
    t <- c(pm25 = onsite$pm25, so2 = onsite$so2, nox = onsite$nox) * mwh / 1e3      # tonnes/yr
    ls <- local_source(app, t, onsite_height, site_cell, i, beta)
    z$gen_twh <- twh; z$co2_t <- onsite$co2 * mwh / 1e3
    z$nox_t <- t[["nox"]]; z$so2_t <- t[["so2"]]; z$pm25_t <- t[["pm25"]]
    z$deaths <- ls$deaths; z$pw_ugm3 <- ls$e / pop_total
    z$water_gen_cons_ML <- onsite$water * mwh / 1e6
    return(list(totals = z, county = NULL, groups = NULL, ses = ls$ses, w = NULL))
  }
  g <- grid_mix(app, subrgn, scenario, shares); m <- g$rates; w <- g$w
  gen <- twh / (1 - loss) * (1 - clean_share); mwh <- gen * 1e6
  z$gen_twh <- gen; z$col <- if (scenario == "custom") "custom" else names(w)
  z$co2_t <- m$co2_kg_mwh * mwh / 1e3; z$nox_t <- m$nox_kg_mwh * mwh / 1e3
  z$so2_t <- m$so2_kg_mwh * mwh / 1e3; z$pm25_t <- m$pm25_kg_mwh * mwh / 1e3
  z$water_gen_cons_ML <- m$wcons_l_mwh * mwh / 1e6; z$water_gen_with_ML <- m$wwith_l_mwh * mwh / 1e6
  comb <- function(M) if (length(w)) as.vector(M[, names(w), drop = FALSE] %*% w) else numeric(nrow(M))
  K <- comb(app$K); E <- comb(app$E); A <- comb(app$A)
  d <- beta * K * gen
  conc <- ifelse(app$counties$pop > 0, E / pmax(app$counties$pop, 1e-9), A) * gen
  z$deaths <- sum(d); z$pw_ugm3 <- sum(E) * gen / pop_total
  z$deaths_host_county <- d[i]; z$deaths_host_state <- sum(d[app$counties$state == app$counties$state[i]])
  county <- data.frame(fips = app$counties$fips, name = app$counties$name, state = app$counties$state,
                       pop = app$counties$pop, dpm_ugm3 = conc, deaths = d)
  groups <- if (is.null(app$groups)) NULL else if (length(w)) setNames(as.vector(app$groups[, names(w), drop = FALSE] %*% w) * gen, rownames(app$groups)) else setNames(numeric(nrow(app$groups)), rownames(app$groups))
  list(totals = z, county = county, groups = groups, ses = ses_values(app, w, gen, beta), w = w, shares = g$shares)
}

#' Exposure and deaths by race/ethnicity, income, poverty and education, from block groups
#' (scripts/06_blockgroups.R). NULL when app_data was built without that step.
#' @return data.frame: group, label, pop, dpm_ugm3 (population-weighted increment), ratio (to everyone),
#'   deaths, deaths_per_million
ses_values <- function(app, w, gen, beta) {
  s <- app$ses; if (is.null(s) || !length(w) || !all(names(w) %in% colnames(s$exposure))) return(NULL)
  ex <- as.vector(s$exposure[, names(w), drop = FALSE] %*% w) * gen
  de <- beta * as.vector(s$mort_weighted[, names(w), drop = FALSE] %*% w) * gen
  data.frame(group = rownames(s$exposure), label = unname(s$labels[rownames(s$exposure)]), pop = unname(s$pop),
             dpm_ugm3 = ex, ratio = if (ex[1] > 0) ex / ex[1] else NA_real_, deaths = de, deaths_per_million = de / unname(s$pop) * 1e6)
}

#' A source released at the site (on-site power plant or backup generators).
#' @param t tonnes per year, named pm25, so2, nox
#' @param site_cell grid-cell row of the site (locate_cell), or NULL to use the cell at the county's interior point (row i)
#' @return list(deaths, e = sum of people x ug/m3, ses = data.frame as ses_values() or NULL)
local_source <- function(app, t, height, site_cell, i, beta) {
  sl <- app$meta$site_layers + 1                            # releases above the highest stored layer use that layer
  w <- layer_weights(min(height, app$meta$layer_mid_m[max(sl)]), app$meta$layer_mid_m)[sl]
  # the site's own grid cell when known, otherwise the cell at the county's interior point
  own <- !is.null(site_cell) && !is.na(site_cell) && !is.null(app$onsite_cells)
  o <- if (own) app$onsite_cells[site_cell, ] else as.data.frame(app$onsite)[i, ]
  k <- e <- 0
  for (p in names(t)) for (l in seq_along(w)) {
    k <- k + t[[p]] * w[l] * o[[sprintf("k_%s_l%d", p, app$meta$site_layers[l])]]
    e <- e + t[[p]] * w[l] * o[[sprintf("e_%s_l%d", p, app$meta$site_layers[l])]]
  }
  ses <- NULL; og <- app$og
  if (!is.null(og) && !is.null(app$ses)) {
    cell <- if (own) site_cell else app$onsite$cell[i] + 1
    if (is.finite(cell) && cell >= 1 && cell <= nrow(og$q)) {
      v <- 10^(og$q[cell, ] / og$scale); v[is.na(v)] <- 0                 # this cell's per-tonne values (see 04_bake_app_data.R)
      wt <- w[og$key$l] * unname(t[og$key$p]); wt[is.na(wt)] <- 0
      agg <- function(q) { j <- og$key$q == q; tapply(v[j] * wt[j], factor(og$key$g[j], levels = og$groups), sum) }
      eg <- as.vector(agg("e")); kg <- as.vector(agg("k"))
      g <- rownames(app$ses$exposure); j <- match(g, og$groups)
      if (!anyNA(j)) {
        pop <- unname(app$ses$pop); ex <- eg[j] / pop; de <- beta * kg[j]
        ses <- data.frame(group = g, label = unname(app$ses$labels[g]), pop = pop, dpm_ugm3 = ex,
                          ratio = if (ex[1] > 0) ex / ex[1] else NA_real_, deaths = de, deaths_per_million = de / pop * 1e6)
      }
    }
  }
  list(deaths = beta * k, e = e, ses = ses)
}

#' Add two group tables (same groups), recomputing the ratios.
add_ses <- function(a, b) {
  if (is.null(b)) return(a); if (is.null(a)) return(b)
  a$dpm_ugm3 <- a$dpm_ugm3 + b$dpm_ugm3; a$deaths <- a$deaths + b$deaths
  a$ratio <- if (a$dpm_ugm3[1] > 0) a$dpm_ugm3 / a$dpm_ugm3[1] else NA_real_; a$deaths_per_million <- a$deaths / a$pop * 1e6; a
}

#' Which block-group rows go together on the exposure chart.
SES_SETS <- list("Race and ethnicity" = c("WhiteNoLat", "Black", "Native", "Asian", "Latino"),
                 "Household income (block-group median)" = paste0("income_q", 1:5),
                 "Poverty" = c("below_poverty", "near_poverty", "above_2x_poverty"),
                 "Education (adults 25+)" = c("no_hs_diploma", "bachelors_plus"))

#' Increment (ug/m3) and deaths in the model's own grid cells `idx`, for a grid result `r` from impact().
#' NULL when the cell-level fields are not stored for that mix (custom mixes).
cell_values <- function(app, r, beta, idx = seq_len(nrow(app$cells$F))) {
  if (is.null(r$w) || !length(r$w) || !all(names(r$w) %in% colnames(app$cells$F))) return(NULL)
  f <- as.vector(app$cells$F[idx, names(r$w), drop = FALSE] %*% r$w) * r$totals$gen_twh
  data.frame(cell = idx, lon = app$cells$clng[idx], lat = app$cells$clat[idx], size_km = app$cells$km[idx],
             pop = app$cells$pop[idx], dpm_ugm3 = f, deaths = beta * app$cells$d0[idx] * f)
}

#' Every supply option side by side.
compare_scenarios <- function(app, ...) {
  do.call(rbind, lapply(unname(SCENARIOS), function(s) impact(app, scenario = s, ...)$totals))
}

# ---- noise: a screening estimate (also used by analysis/06_va_noise.R; assumptions in analysis/06_va_noise_assumptions.md) ----
# Generators: makers' A-weighted level at 7 m, full load, for a 2,500 kW set (Caterpillar 3516C enclosures, Level 2 and
# Level 1; MTU 20V4000 DS2500 open set, exhaust excluded), scaled by rating. Cooling: A-weighted sound power per MW of heat
# rejected by air-cooled chillers (Trane RTAF published data). Spreading: ISO 9613-2 simplified A-weighted method
# (downwind, flat ground, no barriers).
NOISE_GEN <- list(
  quiet   = list(label = "Level 2 sound-attenuated enclosure", lp7 = 74),
  central = list(label = "Level 1 sound-attenuated enclosure", lp7 = 79),
  loud    = list(label = "No enclosure (open set)", lp7 = 97.5))
NOISE_COOL <- list(
  quiet   = list(label = "Extra-low-noise chillers", lw_mw = 92),
  central = list(label = "Low-noise chillers", lw_mw = 95),
  loud    = list(label = "Standard chillers", lw_mw = 98))
NOISE_REF_KW <- 2500
NOISE_H <- c(gen = 3, cool = 15, rec = 1.5)              # source and receiver heights, m
NOISE_ALPHA <- c(gen = 1.9e-3, cool = 1.0e-3)            # air absorption, dB/m (500 Hz and 250 Hz, 10 C, 70% RH)
noise_lw_gen <- function(kw, lp7) lp7 + 20 * log10(7) + 8 + 10 * log10(kw / NOISE_REF_KW)   # sound power from the 7 m level
# Edition: ISO 9613-2:1996 throughout. Checked on 29 Nov 2026 against a public copy of the 1996 text and two independent
# restatements: Table 3 with a'(h) to d'(h) and q; eq. (10) and (11); eq. (12) A_bar = D_z - A_gr > 0; eq. (14)
# D_z = 10 lg[3 + (C2 / lambda) C3 z K_met] with C2 = 20, C3 = 1, at most 20 dB; eq. (18) K_met; Table 2; A.3 A_hous.
# Deliberate departures: (1, cautious) with a barrier the standard's A_gr terms cancel, leaving D_z alone; for hard
# ground (A_gr < 0) that removes the ground reflection, and here the reflection is kept (noise_abar subtracts only a
# positive A_gr); (2, a simplification) one ground factor G serves the source, middle and receiver regions. The 2024 edition changes D_z
# and K_met and is not implemented.
# Ground. "soft": porous ground (grass, fields, woods), ISO 9613-2's alternative A-weighted method (eq. 10), which takes
# sound away. "hard": pavement, water, ice or packed ground (G = 0 in the general method, Table 3), which absorbs nothing
# and reflects: A_gr = -3 - 3q in every band, q = 1 - 30 (hs + hr) / d beyond that distance and 0 inside it. Hard ground is
# the cautious choice: it gives the highest levels the standard allows for flat ground.
# A number between 0 and 1 is the ground factor G of the general method: the share of the path that is porous ground.
noise_agr <- function(d, hs, hr = NOISE_H[["rec"]], ground = "soft")                          # ground attenuation, dB (0 for hard ground: see noise_ground)
  if (!identical(ground, "soft")) 0 * d else pmax(0, 4.8 - (2 * (hs + hr) / 2 / pmax(d, 1)) * (17 + 300 / pmax(d, 1)))
#' ISO 9613-2 general method (section 7.3.1, Table 3): ground attenuation in the eight octave bands, for ground factor G
#' (0 hard, 1 porous) taken as the same near the source, in the middle and near the listener. Negative values are a gain.
#' @return matrix, one row per distance, one column per band of NOISE_BANDS
noise_agr_bands <- function(d, hs, hr, G) {
  d <- pmax(d, 1); G <- pmin(pmax(G, 0), 1); k <- 1 - exp(-d / 50)                 # G: one value, or one per distance
  region <- function(h) cbind(-1.5,
    -1.5 + G * (1.5 + 3.0 * exp(-0.12 * (h - 5)^2) * k + 5.7 * exp(-0.09 * h^2) * (1 - exp(-2.8e-6 * d^2))),
    -1.5 + G * (1.5 + 8.6 * exp(-0.09 * h^2) * k),
    -1.5 + G * (1.5 + 14.0 * exp(-0.46 * h^2) * k),
    -1.5 + G * (1.5 + 5.0 * exp(-0.9 * h^2) * k),
    -1.5 * (1 - G), -1.5 * (1 - G), -1.5 * (1 - G))
  q <- pmax(0, 1 - 30 * (hs + hr) / d)
  region(hs) + region(hr) + cbind(-3 * q, matrix(-3 * q * (1 - G), length(d), 7))
}
#' Net effect of the ground on the level, dB (positive raises the level): reflection less absorption.
#' @param spec A-weighted octave-band spectrum (NOISE_SPEC), needed when `ground` is a number
noise_ground <- function(d, hs, hr = NOISE_H[["rec"]], ground = "soft", spec = NULL) {
  d <- pmax(d, 1)
  if (is.numeric(ground)) {
    if (is.null(spec)) spec <- rep(0, length(NOISE_BANDS))
    w <- 10^(sweep(-outer(d, NOISE_ALPHA_BAND / 1000), 2, spec, "+") / 10)          # each band's share of the level at d, after air absorption
    return(10 * log10(rowSums(w * 10^(-noise_agr_bands(d, hs, hr, ground) / 10)) / rowSums(w)))
  }
  if (ground == "hard") 3 + 3 * pmax(0, 1 - 30 * (hs + hr) / d)
  else 10 * log10(1 + (d^2 + (hs - hr)^2) / (d^2 + (hs + hr)^2)) - noise_agr(d, hs, hr)
}
#' Screening by a wall (ISO 9613-2, section 7.4, diffraction over the top edge of one thin barrier).
#' d: source to listener (m, horizontal); dw: source to wall; H: wall height; freq: Hz. Returns D_z in dB (0 to 20).
#' z is the extra distance sound travels over the top. A wall below the line of sight has z < 0 and gives little or nothing.
noise_barrier <- function(d, hs, hr, dw, H, freq, c0 = 343) {
  d <- pmax(d, 1); ok <- d > dw & dw > 0 & H > 0
  a <- sqrt(dw^2 + (H - hs)^2); b <- sqrt(pmax(d - dw, 0)^2 + (H - hr)^2); direct <- sqrt(d^2 + (hs - hr)^2)
  z <- a + b - direct; z <- ifelse(H < hs + (hr - hs) * dw / d, -z, z)                      # negative when the listener can see over the wall
  kmet <- ifelse(z > 0, exp(-(1 / 2000) * sqrt(a * b * direct / (2 * pmax(z, 1e-9)))), 1)   # downwind bending of sound over the top
  arg <- 3 + 20 * z * freq / c0 * kmet
  ifelse(ok & arg > 1, pmin(10 * log10(pmax(arg, 1)), 20), 0)
}
#' What the wall adds to the level calculation: ISO 9613-2 replaces ground attenuation with the wall when the wall is stronger.
#' Over hard ground nothing is subtracted and the ground reflection is kept, the cautious reading.
#' With a ground factor, the band's own ground attenuation is subtracted where it is positive.
noise_abar <- function(d, hs, hr, dw, H, freq, ground = "soft") {
  agr <- if (is.numeric(ground)) { n <- max(length(d), length(H), length(freq)); j <- match(rep_len(freq, n), NOISE_BANDS)
           pmax(0, noise_agr_bands(rep_len(d, n), hs, hr, ground)[cbind(seq_len(n), j)]) } else noise_agr(d, hs, hr, ground)
  pmax(0, noise_barrier(d, hs, hr, dw, H, freq) - agr)
}
#' Surface density (kg/m2) a wall needs so that sound passing through it is 10 dB below sound passing over it
#' (field-incidence mass law, TL = 20 log10(m f) - 47), never less than ISO 9613-2's 10 kg/m2.
noise_wall_density <- function(dz, freq) pmax(10, 10^((dz + 10 + 47) / 20) / freq)
NOISE_FREQ <- c(gen = 500, cool = 250, hum = 63)        # representative frequencies, Hz (as for air absorption); 63 Hz for low-frequency hum
# Octave bands for the wall calculation. Air absorption (dB/km at 10 C, 70% RH) from ISO 9613-2:1996, Table 2; the
# A-weighting corrections are the standard ones for octave bands (IEC 61672-1).
NOISE_BANDS <- c(63, 125, 250, 500, 1000, 2000, 4000, 8000)
NOISE_AWT <- c(-26.2, -16.1, -8.6, -3.2, 0, 1.2, 1.0, -1.1)
NOISE_ALPHA_BAND <- c(0.1, 0.4, 1.0, 1.9, 3.7, 9.7, 32.8, 117)
# Published A-weighted octave-band sound power, used only for the SHAPE of each spectrum (the total stays as entered).
# Generators: Cummins sound data sheets, full load. Enclosed: 500DFEK (500 kW; MSP-177), the largest set found with
# enclosed octave-band data; "quiet site II" second stage stands for a Level 2 enclosure and first stage for Level 1.
# Open: 2000DQKAB (2,000 kW; MSP-1042), unhoused, exhaust excluded. Chillers: Trane air-cooled Series R sound data
# (appendix RLC-PRB009-EN, largest unit, standard and low-noise options; published unweighted, A-weighted here).
NOISE_SPEC <- list(
  gen = list(quiet   = c(84, 93, 93, 96, 98, 99, 96, 89),
             central = c(101, 108, 105, 108, 111, 109, 106, 99),
             loud    = c(90.6, 106.7, 118.9, 123.4, 121.3, 117.8, 118.7, 120.4)),
  cool = list(quiet   = c(101, 94, 94, 100.5, 95, 89, 83.5, 75) + NOISE_AWT,
              central = c(101, 94, 94, 100.5, 95, 89, 83.5, 75) + NOISE_AWT,
              loud    = c(101, 94.5, 97, 102.5, 100, 95, 86, 79.5) + NOISE_AWT))
noise_spec <- function(kind, case) { s <- NOISE_SPEC[[kind]]; if (case %in% names(s)) s[[case]] else s$central }
#' Reduction in the A-weighted level from a wall, with the barrier applied in each octave band (ISO 9613-2) to a source
#' spectrum `spec` (A-weighted band levels; only their differences matter). The spectrum at the listener allows for air
#' absorption, which removes high frequencies with distance and so lowers what a wall can do far away.
noise_abar_a <- function(d, hs, hr, dw, H, spec, ground = "soft") {
  n <- max(length(d), length(H)); d <- rep_len(d, n); H <- rep_len(H, n)
  w <- sapply(seq_along(NOISE_BANDS), function(i) 10^((spec[i] - NOISE_ALPHA_BAND[i] * d / 1000) / 10))
  a <- sapply(seq_along(NOISE_BANDS), function(i) noise_abar(d, hs, hr, dw, H, NOISE_BANDS[i], ground))
  w <- matrix(w, nrow = n); a <- matrix(a, nrow = n)
  pmax(0, -10 * log10(rowSums(w * 10^(-a / 10)) / rowSums(w)))
}
#' Heaviest requirement over the bands: weight per m2 so that sound through the wall is 10 dB below sound over it in every band.
noise_wall_density_bands <- function(d, hs, hr, dw, H) max(noise_wall_density(noise_barrier(d, hs, hr, dw, H, NOISE_BANDS), NOISE_BANDS))
WALL_MATERIAL <- c("Concrete (2,300 kg/m3)" = 2300, "Timber (600 kg/m3)" = 600, "Steel sheet (7,850 kg/m3)" = 7850)
noise_lp <- function(lw, d, hs, alpha, hr = NOISE_H[["rec"]], ground = "soft", spec = NULL) {   # A-weighted level at d metres
  d <- pmax(d, 1)
  adiv <- 20 * log10(d) + 11
  lw + noise_ground(d, hs, hr, ground, spec) - adiv - alpha * d
}
noise_dist <- function(lw, level, hs, alpha, hr = NOISE_H[["rec"]], ground = "soft", spec = NULL) {                       # metres to fall to `level`
  one <- function(w, h, a) {
    if (!is.finite(w)) return(NA_real_)
    f <- function(d) noise_lp(w, d, h, a, hr, ground, spec) - level
    if (f(1) < 0) return(0)
    if (f(20000) > 0) return(20000)
    uniroot(f, c(1, 20000), tol = 0.5)$root
  }
  n <- max(length(lw), length(hs), length(alpha))
  unname(mapply(one, rep_len(lw, n), rep_len(hs, n), rep_len(alpha, n)))
}
#' The three sources for one site: a routine test (`at_once` engines), an outage (all engines), and cooling.
noise_sources <- function(n, kw, at_once = 1, enclosure = "central", heat_mw = 0, chillers = "central") {
  lw1 <- noise_lw_gen(max(kw, 1), NOISE_GEN[[enclosure]]$lp7)
  data.frame(source = c("Generator test", "Outage: every generator", "Cooling equipment"),
             lw = c(lw1 + 10 * log10(max(min(at_once, n), 1)), lw1 + 10 * log10(max(n, 1)),
                    if (heat_mw > 0) NOISE_COOL[[chillers]]$lw_mw + 10 * log10(heat_mw) else NA),
             hs = NOISE_H[c("gen", "gen", "cool")], alpha = NOISE_ALPHA[c("gen", "gen", "cool")],
             active = c(n > 0 && kw > 0, n > 0 && kw > 0, heat_mw > 0), row.names = NULL)
}

#' Rough count of people living within `r` metres of a point, from the model grid's population (cells of 1 km in cities,
#' up to 48 km elsewhere; census counts of about 2010 carried in the ISRM). People are taken as evenly spread within a cell,
#' so this is an order-of-magnitude figure wherever the circle is smaller than the cell.
noise_people <- function(app, lon, lat, r, n_ring = 12, n_dir = 24) {
  if (is.null(app$cells$W) || !is.finite(r) || r <= 0) return(if (is.finite(r)) 0 else NA_real_)
  xy <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), LCC_PROJ))
  k <- which(app$cells$E > xy[1] - r & app$cells$W < xy[1] + r & app$cells$N > xy[2] - r & app$cells$S < xy[2] + r)
  if (!length(k)) return(NA_real_)
  rr <- r * sqrt((seq_len(n_ring) - 0.5) / n_ring); th <- (seq_len(n_dir) - 0.5) * 2 * pi / n_dir     # equal-area sample points
  px <- xy[1] + as.vector(outer(rr, cos(th))); py <- xy[2] + as.vector(outer(rr, sin(th)))
  dens <- app$cells$pop[k] / ((app$cells$E[k] - app$cells$W[k]) * (app$cells$N[k] - app$cells$S[k]))  # people per m2
  hit <- vapply(seq_along(px), function(j) { i <- which(app$cells$W[k] <= px[j] & px[j] < app$cells$E[k] & app$cells$S[k] <= py[j] & py[j] < app$cells$N[k])
    if (length(i)) dens[i[1]] else 0 }, 0)
  sum(hit) * pi * r^2 / length(px)
}

fmt <- function(x, d = 0) ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))
sig <- function(x, d = 2) ifelse(is.na(x), "-", formatC(signif(x, d), format = "fg", big.mark = ","))

#' People living within `r` metres of a point, from census block groups (data/bg_points.rds, scripts/15_bg_points.R:
#' American Community Survey 2019-2023 population at each block group's interior point). A block group is treated as a
#' disc of its own land area around that point with people spread evenly, and counted by the share of the disc inside
#' the circle, so a circle smaller than the block group takes a share of its people and not all or none.
#' @param pts list(x, y, pop, rad): interior point in the model's projection (m), people, radius of the equal-area disc (m)
noise_people_bg <- function(pts, lon, lat, r) {
  if (is.null(pts) || !is.finite(r) || r <= 0) return(if (is.finite(r)) 0 else NA_real_)
  xy <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), LCC_PROJ))
  k <- which(abs(pts$x - xy[1]) < r + pts$rad & abs(pts$y - xy[2]) < r + pts$rad); if (!length(k)) return(0)
  D <- sqrt((pts$x[k] - xy[1])^2 + (pts$y[k] - xy[2])^2); R <- pts$rad[k]
  sum(pts$pop[k] * circle_overlap(D, r, R) / (pi * R^2))
}
#' Area shared by two circles of radius r1 and r2 whose centres are D apart.
circle_overlap <- function(D, r1, r2) {
  n <- max(length(D), length(r1), length(r2)); D <- rep_len(D, n); r1 <- rep_len(r1, n); r2 <- rep_len(r2, n)
  out <- numeric(n); inside <- D <= abs(r1 - r2); apart <- D >= r1 + r2
  out[inside] <- pi * pmin(r1, r2)[inside]^2
  m <- !inside & !apart
  if (any(m)) { d <- D[m]; a <- r1[m]; b <- r2[m]
    out[m] <- a^2 * acos(pmin(1, pmax(-1, (d^2 + a^2 - b^2) / (2 * d * a)))) + b^2 * acos(pmin(1, pmax(-1, (d^2 + b^2 - a^2) / (2 * d * b)))) -
      0.5 * sqrt(pmax(0, (-d + a + b) * (d + a - b) * (d - a + b) * (d + a + b))) }
  out
}

# ---- Terrain for the noise screen ---------------------------------------------------------------------------
# Elevation: "Terrain Tiles" (Mapzen/Tilezen, hosted by AWS Open Data; in the US built from USGS 3DEP), Terrarium PNG
# encoding, metres = R * 256 + G + B / 256 - 32768. Zoom 12 is about 30 m a pixel at 39 N. Bare earth: no buildings or trees.
DEM_URL <- Sys.getenv("USLOAD_DEM_URL", unset = "https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png")
DEM_ZOOM <- 12
.dem_cache <- new.env()
http_raw <- function(u) {
  con <- url(u, "rb", headers = c("User-Agent" = "us-load-impacts research app (github.com/pdez90/us-load-impacts)")); on.exit(close(con), add = TRUE)
  out <- raw(); repeat { b <- readBin(con, "raw", 1e6); if (!length(b)) break; out <- c(out, b) }; out
}
dem_px <- function(lon, lat, z) { n <- 256 * 2^z; list(x = (lon + 180) / 360 * n, y = (1 - asinh(tan(lat * pi / 180)) / pi) / 2 * n) }
dem_decode <- function(raw) { a <- png::readPNG(raw); (a[, , 1] * 255 * 256 + a[, , 2] * 255 + a[, , 3] * 255 / 256) - 32768 }
dem_tile <- function(z, x, y, timeout = 8) {
  key <- sprintf("%d/%d/%d", z, x, y); if (!is.null(.dem_cache[[key]])) return(.dem_cache[[key]])
  u <- sprintf(DEM_URL, z, x, y)
  raw <- if (grepl("^https?://", u)) {
    old <- options(timeout = timeout); on.exit(options(old), add = TRUE)
    http_raw(u)
  } else readBin(u, "raw", file.size(u))
  m <- dem_decode(raw); stopifnot(all(dim(m) == 256))
  if (length(ls(.dem_cache)) > 200) rm(list = ls(.dem_cache), envir = .dem_cache)
  assign(key, m, envir = .dem_cache); m
}
#' Elevation mosaic covering `radius` metres around a point. Stops with an error if a tile cannot be read.
dem_fetch <- function(lon, lat, radius = 5000, z = DEM_ZOOM) {
  dy <- radius / 111320; dx <- dy / cos(lat * pi / 180)
  a <- dem_px(lon - dx, lat + dy, z); b <- dem_px(lon + dx, lat - dy, z)
  xs <- floor(a$x / 256):floor(b$x / 256); ys <- floor(a$y / 256):floor(b$y / 256); stopifnot(length(xs) * length(ys) <= 12)
  m <- do.call(rbind, lapply(ys, function(y) do.call(cbind, lapply(xs, function(x) dem_tile(z, x, y)))))
  list(m = m, px0 = xs[1] * 256, py0 = ys[1] * 256, z = z)
}
#' Elevation (m) at points, bilinear between pixel centres.
dem_at <- function(dem, lon, lat) {
  p <- dem_px(lon, lat, dem$z); cx <- p$x - dem$px0 + 0.5; cy <- p$y - dem$py0 + 0.5
  cx <- pmin(pmax(cx, 1), ncol(dem$m)); cy <- pmin(pmax(cy, 1), nrow(dem$m))
  x0 <- pmin(floor(cx), ncol(dem$m) - 1); y0 <- pmin(floor(cy), nrow(dem$m) - 1); fx <- cx - x0; fy <- cy - y0
  dem$m[cbind(y0, x0)] * (1 - fx) * (1 - fy) + dem$m[cbind(y0, x0 + 1)] * fx * (1 - fy) + dem$m[cbind(y0 + 1, x0)] * (1 - fx) * fy + dem$m[cbind(y0 + 1, x0 + 1)] * fx * fy
}
TERRAIN_D <- c(seq(25, 1000, 25), seq(1050, 5000, 50))        # distances along each direction, m
#' Ground elevation along `n_dir` compass directions from a point. th is the bearing, clockwise from north.
terrain_profiles <- function(dem, lon, lat, d = TERRAIN_D, n_dir = 36) {
  th <- (seq_len(n_dir) - 1) * 2 * pi / n_dir
  g <- t(sapply(th, function(t) dem_at(dem, lon + d * sin(t) / (111320 * cos(lat * pi / 180)), lat + d * cos(t) / 111320)))
  list(z0 = dem_at(dem, lon, lat), g = g, th = th, d = d)
}
#' Largest extra path length (m) over the terrain between a source and each point of one profile, with the path's two legs.
#' Terrain counts only where it stands more than `margin` metres above the line of sight (allowance for elevation error).
terrain_path <- function(g, z0, d, hs, hr, margin = 3) {
  n <- length(d); z <- a <- b <- numeric(n); zs <- z0 + hs
  for (j in seq_len(n)[-1]) { i <- seq_len(j - 1); zr <- g[j] + hr; top <- g[i] - margin
    ob <- top > zs + (zr - zs) * d[i] / d[j]; if (!any(ob)) next
    aa <- sqrt(d[i]^2 + (top - zs)^2); bb <- sqrt((d[j] - d[i])^2 + (top - zr)^2); zz <- ifelse(ob, aa + bb - sqrt(d[j]^2 + (zr - zs)^2), -Inf)
    k <- which.max(zz); z[j] <- max(zz[k], 0); a[j] <- aa[k]; b[j] <- bb[k] }
  list(z = z, a = a, b = b)
}
#' A-weighted loss from terrain (dB) for each direction and distance: ISO 9613-2's barrier formula for the single highest
#' obstruction (top edge, capped at 20 dB), in octave bands with the source spectrum, less any positive ground attenuation.
terrain_loss <- function(prof, hs, hr, spec, ground = "hard", margin = 3, c0 = 343) {
  d <- prof$d; w <- 10^(sweep(-outer(d, NOISE_ALPHA_BAND / 1000), 2, spec, "+") / 10)
  agr <- if (is.numeric(ground)) pmax(0, noise_agr_bands(d, hs, hr, ground)) else matrix(noise_agr(d, hs, hr, ground), length(d), length(NOISE_BANDS))
  t(sapply(seq_len(nrow(prof$g)), function(k) {
    p <- terrain_path(prof$g[k, ], prof$z0, d, hs, hr, margin); if (!any(p$z > 0)) return(numeric(length(d)))
    direct <- sqrt(d^2 + (prof$g[k, ] + hr - prof$z0 - hs)^2)
    kmet <- ifelse(p$z > 0, exp(-(1 / 2000) * sqrt(p$a * p$b * direct / (2 * pmax(p$z, 1e-9)))), 1)
    dz <- sapply(NOISE_BANDS, function(f) pmin(10 * log10(3 + 20 * p$z * f / c0 * kmet), 20))
    ab <- dz - agr; ab[ab < 0] <- 0; ab[p$z <= 0, ] <- 0
    pmax(0, -10 * log10(rowSums(w * 10^(-ab / 10)) / rowSums(w)))
  }))
}
#' People inside a shape given by one radius per compass direction (bearings th, clockwise from north), from block-group
#' discs (see noise_people_bg), each sampled at 61 points.
noise_people_bg_dir <- function(pts, lon, lat, th, r) {
  if (is.null(pts) || !length(r) || !any(is.finite(r))) return(NA_real_)
  r[!is.finite(r)] <- 0; rmax <- max(r); if (rmax <= 0) return(0)
  xy <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), LCC_PROJ))
  k <- which(abs(pts$x - xy[1]) < rmax + pts$rad & abs(pts$y - xy[2]) < rmax + pts$rad); if (!length(k)) return(0)
  cnt <- c(1, 6, 12, 18, 24); rr <- rep(sqrt((cumsum(cnt) - cnt / 2) / sum(cnt)), cnt); rr[1] <- 0             # 61 points, equal areas of a unit disc
  aa <- unlist(lapply(seq_along(cnt), function(m) (seq_len(cnt[m]) - 1) * 2 * pi / cnt[m] + m * 0.3))
  north <- LCC_north(lon, lat)
  tot <- 0
  for (s in seq_along(rr)) { dx <- pts$x[k] + pts$rad[k] * rr[s] * cos(aa[s]) - xy[1]; dy <- pts$y[k] + pts$rad[k] * rr[s] * sin(aa[s]) - xy[2]
    bearing <- (atan2(dx, dy) - north) %% (2 * pi); j <- (round(bearing / (2 * pi) * length(th)) %% length(th)) + 1
    tot <- tot + sum(pts$pop[k] * (sqrt(dx^2 + dy^2) <= r[j])) }
  tot / length(rr)
}
#' Angle (radians, clockwise) of true north from the projection's +y axis at a point.
LCC_north <- function(lon, lat) {
  p <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), sf::st_point(c(lon, lat + 0.01)), crs = 4326), LCC_PROJ))
  atan2(p[2, 1] - p[1, 1], p[2, 2] - p[1, 2])
}

# ---- Land cover for the noise screen ------------------------------------------------------------------------
# USGS National Land Cover Database 2021 (30 m), read as a picture from the MRLC map service and turned back into
# classes by its colours. G is the ground factor given to each class: 1 porous, 0 hard. These are judgements, set on
# the cautious side: water, wetlands with standing water, bare rock and built-up land count as hard; lawns and parks
# in developed areas as half; low-intensity development (20-49% paved) as a quarter. Colours not listed count as hard.
NLCD_URL <- Sys.getenv("USLOAD_NLCD_URL", unset = paste0("https://www.mrlc.gov/geoserver/mrlc_display/NLCD_2021_Land_Cover_L48/wms?service=WMS&version=1.1.1",
  "&request=GetMap&layers=NLCD_2021_Land_Cover_L48&styles=&srs=EPSG:4326&bbox=%s&width=%d&height=%d&format=image/png"))
NLCD_CLASS <- data.frame(
  code = c(11, 12, 21, 22, 23, 24, 31, 41, 42, 43, 52, 71, 81, 82, 90, 95),
  hex = c("#476BA0", "#D1DDF9", "#DDC9C9", "#D89382", "#ED0000", "#AA0000", "#B2ADA3", "#68AA63", "#1C6330", "#B5C98E", "#CCBA7C", "#E2E2C1", "#DBD83D", "#AA7028", "#BAD8EA", "#70A3BA"),
  label = c("Open water", "Ice and snow", "Developed, open space", "Developed, low intensity", "Developed, medium intensity", "Developed, high intensity", "Barren land",
            "Deciduous forest", "Evergreen forest", "Mixed forest", "Shrub", "Grassland", "Pasture and hay", "Cultivated crops", "Woody wetlands", "Emergent wetlands"),
  G = c(0, 0, 0.5, 0.25, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 0.5, 0))
landcover_decode <- function(raw) {
  a <- png::readPNG(raw); hex <- sprintf("#%02X%02X%02X", round(a[, , 1] * 255), round(a[, , 2] * 255), round(a[, , 3] * 255))
  i <- match(hex, NLCD_CLASS$hex); G <- NLCD_CLASS$G[i]; G[is.na(G)] <- 0
  list(G = matrix(G, nrow(a), ncol(a)), code = matrix(NLCD_CLASS$code[i], nrow(a), ncol(a)))
}
#' Land cover for `radius` metres around a point. Stops with an error if the map service does not answer with a picture.
landcover_fetch <- function(lon, lat, radius = 5000, px = 360, timeout = 10) {
  dy <- radius / 111320; dx <- dy / cos(lat * pi / 180); bb <- c(lon - dx, lat - dy, lon + dx, lat + dy)
  raw <- if (grepl("^https?://", NLCD_URL)) { old <- options(timeout = timeout); on.exit(options(old), add = TRUE)
    http_raw(sprintf(NLCD_URL, paste(sprintf("%.5f", bb), collapse = ","), px, px)) } else readBin(NLCD_URL, "raw", file.size(NLCD_URL))
  c(landcover_decode(raw), list(west = bb[1], south = bb[2], east = bb[3], north = bb[4]))
}
landcover_at <- function(lc, lon, lat, what = "G") {
  m <- lc[[what]]; col <- pmin(pmax(ceiling((lon - lc$west) / (lc$east - lc$west) * ncol(m)), 1), ncol(m))
  row <- pmin(pmax(ceiling((lc$north - lat) / (lc$north - lc$south) * nrow(m)), 1), nrow(m)); m[cbind(as.vector(row), as.vector(col))]
}
#' Ground factor for each direction and distance: the average of G along the path from the site out to that distance.
landcover_profiles <- function(lc, lon, lat, d = TERRAIN_D, n_dir = 36) {
  th <- (seq_len(n_dir) - 1) * 2 * pi / n_dir; w <- diff(c(0, d))
  G <- t(sapply(th, function(t) { g <- landcover_at(lc, lon + d * sin(t) / (111320 * cos(lat * pi / 180)), lat + d * cos(t) / 111320); cumsum(g * w) / cumsum(w) }))
  list(G = G, th = th, d = d)
}
