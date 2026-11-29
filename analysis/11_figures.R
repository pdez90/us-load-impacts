# =============================================================================
# 11_figures.R  --  figures for the manuscript, drawn from the repository's own outputs
# -----------------------------------------------------------------------------
# Run: Rscript analysis/11_figures.R        (after analysis/05, 06, 09 and 10)
# In : data/va_permits.rds, analysis/output/va_noise_methods.csv, chen2026_comparison_states.csv,
#      va_aermod_results.csv, va_aermod_runs.csv, va_noise_map.png (drawn by analysis/06)
# Out: analysis/output/figures/fig1_tool ... fig6_no2_distance, each as .png (300 dpi) and .pdf;
#      fig4 is analysis/06's map, copied under its figure number
# Colours: one fixed order for series; text is always dark grey, never the series colour.
# =============================================================================
source("R/calc.R")
OUT <- "analysis/output"; FIG <- file.path(OUT, "figures"); dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e6e6e6"
BLUE <- "#257de0"; ORANGE <- "#f47230"; AQUA <- "#00b894"; YELLOW <- "#f2a600"; GREY <- "#b8b8b8"
fmtn <- function(x) formatC(x, format = "d", big.mark = ",")
draw <- function(name, w, h, expr) {                         # the same drawing to a PNG and a PDF
  f <- function() { par(family = "sans", col.axis = INK2, col.lab = INK, col.main = INK, fg = INK2, cex.main = 1, font.main = 1, cex.lab = 0.85, cex.axis = 0.8); expr() }
  png(file.path(FIG, paste0(name, ".png")), width = w, height = h, units = "in", res = 300); f(); dev.off()
  pdf(file.path(FIG, paste0(name, ".pdf")), width = w, height = h); f(); dev.off()
  cat("wrote", file.path(FIG, paste0(name, ".png")), "\n")
}

# ---- Figure 1: what the tool takes and what it returns -------------------------------------------------
draw("fig1_tool", 7.2, 3.9, function() {
  par(mar = c(0, 0, 0, 0)); plot(NA, xlim = c(0, 100), ylim = c(0, 54), axes = FALSE, xlab = "", ylab = "")
  box_ <- function(x0, y0, x1, y1, title, lines, fill = "#f5f7fa", border = "#c9d1da") {
    rect(x0, y0, x1, y1, col = fill, border = border, lwd = 1)
    text(x0 + 1.5, y1 - 2.6, title, adj = c(0, 0.5), font = 2, cex = 0.78, col = INK)
    if (length(lines)) text(x0 + 1.5, y1 - 5.6 - 3.1 * (seq_along(lines) - 1), lines, adj = c(0, 0.5), cex = 0.66, col = INK2)
  }
  arr <- function(x0, y0, x1, y1) arrows(x0, y0, x1, y1, length = 0.07, col = INK2, lwd = 1.2)
  text(13.5, 52, "What a resident or planner enters", font = 2, cex = 0.8, col = INK)
  text(50, 52, "What the tool does, from public data", font = 2, cex = 0.8, col = INK)
  text(86.5, 52, "What comes back", font = 2, cex = 0.8, col = INK)
  box_(0, 31, 27, 49, "From the application", c("Location", "Capacity (MW)", "Cooling type", "Backup generators"), "#eaf2fd", "#9dc8f7")
  box_(0, 9, 27, 27, "Assumptions, all editable", c("Load factor, PUE", "Which power plants respond", "Health response to PM2.5", "Ground, terrain, enclosures"), "#eaf2fd", "#9dc8f7")
  box_(34, 38, 66, 49, "Electricity and supply", c("eGRID2023 plants and grid losses", "average, marginal or own mix"))
  box_(34, 24.5, 66, 35.5, "Air quality and health", c("InMAP source-receptor matrix", "census block-group population"))
  box_(34, 11, 66, 22, "Next to the site (experimental)", c("ISO 9613-2 noise with terrain,", "land cover and walls"))
  box_(34, 0, 66, 8.5, "Existing facilities", "permits and open inventories")
  box_(73, 38, 100, 49, "Climate and water", c("CO2, NOx, SO2, PM2.5", "water on site and at plants"), "#e6f8f4", "#7fdcc9")
  box_(73, 24.5, 100, 35.5, "Health and equity", c("PM2.5 deaths, and where", "exposure by race and income"), "#e6f8f4", "#7fdcc9")
  box_(73, 11, 100, 22, "Neighbours", c("noise by distance and direction", "people inside each level"), "#e6f8f4", "#7fdcc9")
  box_(73, 0, 100, 8.5, "Context", "the same for listed facilities", "#e6f8f4", "#7fdcc9")
  arr(27, 40, 34, 43.5); arr(27, 18, 34, 30); arr(27, 16, 34, 16.5)
  arr(50, 38, 50, 35.5); arr(66, 43.5, 73, 43.5); arr(66, 30, 73, 30); arr(66, 16.5, 73, 16.5); arr(66, 4.2, 73, 4.2)
})

# ---- Figure 2: deaths by state, this tool against Chen et al. ------------------------------------------
ch <- read.csv(file.path(OUT, "chen2026_comparison_states.csv"))
ch <- ch[is.finite(ch$chen_pm_est) & is.finite(ch$nb_gemm) & ch$chen_pm_est > 0 & ch$nb_gemm > 0, ]
draw("fig2_chen_states", 4.6, 4.4, function() {
  par(mar = c(4.2, 4.4, 0.8, 0.8), mgp = c(2.6, 0.7, 0), las = 1)
  lim <- range(c(ch$chen_pm_est, ch$nb_gemm)); lim <- c(max(lim[1] * 0.8, 0.05), lim[2] * 1.3)
  plot(ch$chen_pm_est, ch$nb_gemm, log = "xy", xlim = lim, ylim = lim, type = "n", xaxt = "n", yaxt = "n",
       xlab = "Chen et al. (2026), PM2.5 deaths a year", ylab = "This tool, PM2.5 deaths a year", bty = "n")
  at <- c(0.1, 0.3, 1, 3, 10, 30, 100); abline(h = at, v = at, col = GRID); axis(1, at, at, col = GRID, col.ticks = INK2); axis(2, at, at, col = GRID, col.ticks = INK2)
  abline(0, 1, col = INK2, lty = 2); text(lim[1] * 1.6, lim[1] * 2.1, "equal", cex = 0.7, col = INK2, srt = 45)
  points(ch$chen_pm_est, ch$nb_gemm, pch = 21, bg = BLUE, col = "white", cex = 1.15, lwd = 1)
  big <- order(-(ch$chen_pm_est + ch$nb_gemm))[1:6]; above <- ch$nb_gemm[big] > ch$chen_pm_est[big]
  text(ch$chen_pm_est[big], ch$nb_gemm[big], ch$state[big], pos = ifelse(above, 2, 4), cex = 0.62, col = INK, offset = 0.35)
  legend("topleft", bty = "n", cex = 0.72, text.col = INK2, legend = sprintf("%d states; correlation %.2f", nrow(ch), cor(ch$chen_pm_est, ch$nb_gemm)))
})

# ---- Figure 3: Virginia generators under four operating cases -------------------------------------------
va <- readRDS("data/va_permits.rds"); S <- va$sites; eq <- !is.na(S$total_ekw) & !is.na(S$engines) & S$engines > 0
sm <- function(v, k = TRUE) sum(v[k], na.rm = TRUE); TON <- 0.90718474
cases <- data.frame(case = c("Reported\nlevel\n(191 permits)", "Routine\ntesting\n(171)", "Testing + 50 h\ngrid support\n(171)", "Permitted\nmaximum\n(191)"),
  nox = c(sm(S$nox_rep), sm(S$nox_test), sm(S$nox_grid), sm(S$nox_tpy) * TON),
  d = c(sm(S$deaths_rep), sm(S$deaths_test), sm(S$deaths_grid), sm(S$deaths_max)),
  chem = c(sm(S$deaths_rep_chem), sm(S$deaths_test_chem), sm(S$deaths_grid_chem), sm(S$deaths_max_chem)))
cases$orel <- cases$d * CRF$orellano$beta / CRF$krewski$beta
draw("fig3_va_cases", 7.2, 3.4, function() {
  par(mfrow = c(1, 2), mar = c(3.6, 4.6, 1.8, 0.6), mgp = c(3.3, 0.6, 0), las = 1)
  x <- seq_len(nrow(cases)); xl <- function() text(x, par("usr")[3] - diff(par("usr")[3:4]) * 0.04, cases$case, adj = c(0.5, 1), cex = 0.56, col = INK2, xpd = NA)
  plot(NA, xlim = c(0.5, 4.5), ylim = c(0, max(cases$nox) * 1.12), xaxt = "n", xlab = "", ylab = "NOx, tonnes a year", bty = "n", yaxt = "n")
  ay <- pretty(c(0, max(cases$nox))); abline(h = ay, col = GRID); axis(2, ay, fmtn(ay), col = NA, col.ticks = NA)
  rect(x - 0.3, 0, x + 0.3, cases$nox, col = BLUE, border = NA); text(x, cases$nox, fmtn(round(cases$nox)), pos = 3, cex = 0.7, col = INK)
  xl(); title("a  Emissions", adj = 0, cex.main = 0.9, font.main = 2)
  plot(NA, xlim = c(0.5, 4.5), ylim = c(0, max(cases$orel) * 1.12), xaxt = "n", xlab = "", ylab = "PM2.5 deaths a year", bty = "n", yaxt = "n")
  ay <- pretty(c(0, max(cases$orel))); abline(h = ay, col = GRID); axis(2, ay, ay, col = NA, col.ticks = NA)
  segments(x, cases$chem, x, cases$orel, col = GREY, lwd = 2)
  points(x, cases$orel, pch = 24, bg = ORANGE, col = "white", cex = 1.1); points(x, cases$chem, pch = 25, bg = AQUA, col = "white", cex = 1.1)
  points(x, cases$d, pch = 21, bg = BLUE, col = "white", cex = 1.5); text(x + 0.12, cases$d, sprintf("%.1f", cases$d), adj = 0, cex = 0.7, col = INK)
  xl(); title("b  Deaths", adj = 0, cex.main = 0.9, font.main = 2)
  legend("topleft", bty = "n", cex = 0.66, text.col = INK, pch = c(24, 21, 25), pt.bg = c(ORANGE, BLUE, AQUA), col = "white", pt.cex = c(1, 1.3, 1),
         legend = c("Orellano et al. response", "Krewski et al. response (main)", "Krewski, 2012 chemistry"))
})

# ---- Figure 4: modelled noise in Northern Virginia (levels saved by analysis/06) ----------------------------
if (file.exists("build/va_noise_grid.csv")) {
  suppressPackageStartupMessages(library(sf)); CRS_VA <- 3968; CELL <- 50
  g <- read.csv("build/va_noise_grid.csv"); st <- read.csv("build/va_noise_grid_sites.csv")
  bb <- st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = -77.75, ymin = 38.68, xmax = -77.33, ymax = 39.15), crs = 4326)), CRS_VA))
  g <- g[g$x > bb[["xmin"]] & g$x < bb[["xmax"]] & g$y > bb[["ymin"]] & g$y < bb[["ymax"]], ]
  xs <- seq(floor(bb[["xmin"]] / CELL), ceiling(bb[["xmax"]] / CELL)); ys <- seq(floor(bb[["ymin"]] / CELL), ceiling(bb[["ymax"]] / CELL))
  toM <- function(v) { M <- matrix(NA_real_, length(xs), length(ys)); M[cbind(match(round(g$x / CELL), xs), match(round(g$y / CELL), ys))] <- v; M }
  cty <- st_transform(readRDS("data/app_data.rds")$counties, CRS_VA); cty <- cty[substr(cty$fips, 1, 2) %in% c("51", "24", "11"), ]
  places <- data.frame(name = c("Leesburg", "Ashburn", "Sterling", "Dulles Airport", "Chantilly", "Gainesville", "Manassas"),
                       lon = c(-77.5636, -77.4874, -77.4286, -77.4565, -77.4311, -77.6139, -77.4753), lat = c(39.1157, 39.0438, 39.0062, 38.9531, 38.8943, 38.7957, 38.7509))
  pl <- st_coordinates(st_transform(st_as_sf(places, coords = c("lon", "lat"), crs = 4326), CRS_VA))
  brk <- c(45, 50, 55, 60, 65, 200); pal <- c("#fde3cf", "#f9bf96", "#f2915c", "#d95a3a", "#a3232b")       # one hue, light to dark
  draw("fig4_va_noise_map", 7.2, 5.0, function() {
    layout(matrix(c(1, 2, 3, 3), 2, byrow = TRUE), heights = c(1, 0.12)); par(mar = c(0.3, 0.3, 1.6, 0.3))
    for (v in c("lev_cool", "lev_outage")) {
      plot(NA, xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], asp = 1, axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
      u <- par("usr"); rect(u[1], u[3], u[2], u[4], col = "#f7f7f5", border = NA)
      image(xs * CELL, ys * CELL, toM(g[[v]]), breaks = brk, col = pal, add = TRUE, useRaster = TRUE)
      plot(st_geometry(cty), add = TRUE, border = "#8a8a8a", lwd = 0.7)
      points(st$x, st$y, pch = 16, cex = 0.28, col = INK)
      text(pl[, 1], pl[, 2], places$name, cex = 0.62, col = INK, font = 3, pos = 4, offset = 0.25)
      x0 <- u[1] + 1500; y0 <- u[3] + 1500; segments(x0, y0, x0 + 5000, y0, lwd = 2, col = INK); text(x0 + 2500, y0, "5 km", pos = 3, cex = 0.62, col = INK)
      box(col = "#c9c9c9")
      title(c(lev_cool = "a  Cooling equipment, running continuously", lev_outage = "b  Outage: every generator running")[[v]], adj = 0, cex.main = 0.85, font.main = 2)
    }
    par(mar = c(0, 0, 0, 0)); plot.new()
    legend("center", horiz = TRUE, bty = "n", fill = pal, border = NA, legend = c("45-50", "50-55", "55-60", "60-65", "65 or more"), title = "Modelled level, dB(A)", cex = 0.72, text.col = INK, title.col = INK)
  })
} else cat("build/va_noise_grid.csv not found: run analysis/06_va_noise.R first; fig4 not drawn\n")

# ---- Figure 5: noise, people inside 45 dB(A) of cooling, by what is assumed about the ground ---------------
M <- read.csv(file.path(OUT, "va_noise_methods.csv")); M <- M[M$source == "cool" & M$level_dba == 45, ]
ord <- c("soft_flat", "hard_flat", "hard_terrain", "map_terrain", "hard_terrain_at_bldg", "hard_terrain_bldg"); ord <- ord[ord %in% M$method]
lab <- c(soft_flat = "Soft ground, flat", hard_flat = "Hard ground, flat", hard_terrain = "Hard ground, terrain (headline)", map_terrain = "Land-cover ground, terrain",
         hard_terrain_at_bldg = "Hard ground, terrain,\npeople placed at buildings", hard_terrain_bldg = "As above, and rows of\nbuildings screen sound")
get <- function(m, cs) { v <- M$people[M$method == m & M$case == cs]; if (length(v)) v[1] / 1e3 else NA }
N <- data.frame(method = ord, central = sapply(ord, get, "central"), quiet = sapply(ord, get, "quiet"), loud = sapply(ord, get, "loud"))
draw("fig5_noise_ground", 6.4, 3.6, function() {
  par(mar = c(5.2, 11.5, 0.6, 2.4), mgp = c(2.2, 0.6, 0), las = 1); y <- rev(seq_len(nrow(N)))
  plot(NA, xlim = c(0, max(N$loud, na.rm = TRUE) * 1.08), ylim = c(0.4, nrow(N) + 0.6), yaxt = "n", xaxt = "n", bty = "n", ylab = "",
       xlab = "People where cooling noise is 45 dB(A) or more (thousands)")
  ax <- pretty(c(0, max(N$loud, na.rm = TRUE))); abline(v = ax, col = GRID); axis(1, ax, fmtn(ax), col = NA, col.ticks = NA)
  rect(0, y - 0.3, N$central, y + 0.3, col = ifelse(N$method == "hard_terrain", BLUE, "#9dc8f7"), border = NA)
  segments(N$quiet, y, N$loud, y, col = INK, lwd = 1.3); segments(c(N$quiet, N$loud), rep(y, 2) - 0.12, c(N$quiet, N$loud), rep(y, 2) + 0.12, col = INK, lwd = 1.3)
  text(N$loud, y, fmtn(round(N$central)), pos = 4, cex = 0.72, col = INK, xpd = NA)
  axis(2, y, lab[N$method], tick = FALSE, cex.axis = 0.72)
  mtext("Bar and number: central equipment case. Line: quietest to loudest chillers.", side = 1, line = 3.8, cex = 0.62, col = INK2, adj = 0)
})

# ---- Figure 6: 1-hour NO2 against distance -----------------------------------------------------------------
A <- read.csv(file.path(OUT, "va_aermod_results.csv")); R <- read.csv(file.path(OUT, "va_aermod_runs.csv"))
A <- A[A$stat == "h1h", ]; runs <- R[R$run %in% A$run & R$pollutant == "NO2", ]
draw("fig6_no2_distance", 7.2, 3.5, function() {
  par(mfrow = c(1, 2), mar = c(3.8, 4.6, 1.6, 0.8), mgp = c(2.5, 0.6, 0), las = 1)
  panel <- function(rr, labs, cols, ttl) {
    d <- A[A$run %in% rr, ]; yl <- c(min(d$max) / 6, max(d$max) * 1.5)
    plot(NA, xlim = range(d$distance_m), ylim = yl, log = "xy", xaxt = "n", yaxt = "n", bty = "n", xlab = "Distance from the engines", ylab = expression("1-hour NO"[2] * ", worst hour (" * mu * "g/m"^3 * ")"))
    ax <- c(50, 100, 200, 500, 1000, 2000, 5000); ay <- c(3, 10, 30, 100, 300, 1000, 3000, 10000); ay <- ay[ay >= yl[1] & ay <= yl[2]]
    abline(v = ax, h = ay, col = GRID); axis(1, ax, c("50", "100", "200", "500", "1 km", "2 km", "5 km"), col = NA, col.ticks = NA, cex.axis = 0.75); axis(2, ay, fmtn(ay), col = NA, col.ticks = NA, cex.axis = 0.8)
    abline(h = 188, lty = 2, col = INK); text(min(d$distance_m), 188, "standard, 188", adj = c(0, -0.5), cex = 0.62, col = INK)
    for (i in seq_along(rr)) { k <- d[d$run == rr[i], ]; k <- k[order(k$distance_m), ]; lines(k$distance_m, k$max, col = cols[i], lwd = 2); points(k$distance_m, k$max, pch = 21, bg = cols[i], col = "white", cex = 0.75) }
    legend("bottomleft", bty = "n", cex = 0.62, text.col = INK, lwd = 2, col = cols, legend = labs, inset = c(0, 0.01)); title(ttl, adj = 0, cex.main = 0.85, font.main = 2)
  }
  e <- runs[runs$pick == "one engine", ]; e <- e[order(e$stack_m), ]
  panel(e$run, sprintf("%g m stack", e$stack_m), c(ORANGE, BLUE, AQUA), "a  One 2,500 kW engine at full load")
  s <- runs[grepl("outage", runs$case), ]; s <- s[order(-s$engines), ]
  panel(s$run, sprintf("%s site, %d engines", c(largest = "Largest", median = "Median", `lower quartile` = "Lower-quartile")[s$pick], s$engines), c(ORANGE, BLUE, AQUA), "b  Outage: every engine at a site")
})
cat("Figures are in", FIG, "\n")
