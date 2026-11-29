# =============================================================================
# 16_va_buildings.R  --  building footprints near Virginia's permitted data centers,
#                        for the noise analysis (analysis/06_va_noise.R)
# -----------------------------------------------------------------------------
# In : data-raw/buildings/*.geojson               Microsoft US Building Footprints (ODbL), one file per state, unzipped.
#                                                 Virginia.geojson is needed; Maryland.geojson and DistrictofColumbia.geojson
#                                                 are used if present (a few Loudoun sites are within 5 km of the Potomac).
#      analysis/output/va_permits_sites.csv       (analysis/05: site points)
#      data-raw/cb_2023_us_bg_500k/               block groups (VA, MD, DC are read)
# Out: build/va_buildings.csv                     x, y (EPSG:3968, metres), area_m2, GEOID of the block group, for every
#                                                 building in a block group that comes within 5 km of a located site
#      build/va_buildings_report.txt
# The whole of each such block group is kept, because the noise analysis shares a block group's people among all of
# its buildings. Reading a state file takes a few minutes and several GB of memory.
# =============================================================================
suppressPackageStartupMessages({ library(data.table); library(sf) })
sf_use_s2(FALSE)
CRS_VA <- 3968; REACH <- 5000
files <- list.files("data-raw/buildings", "\\.geojson$", full.names = TRUE)
if (!length(files)) stop("no .geojson files in data-raw/buildings; see README (Noise screening)")
S <- fread("analysis/output/va_permits_sites.csv"); S <- S[!is.na(lon) & !is.na(lat) & !grepl("^county", placed)]
zone <- st_union(st_buffer(st_transform(st_as_sf(S, coords = c("lon", "lat"), crs = 4326), CRS_VA), REACH))
shp <- Sys.getenv("BG_SHP", "data-raw/cb_2023_us_bg_500k/cb_2023_us_bg_500k.shp"); lyr <- sub("\\.shp$", "", basename(shp))
bg <- st_transform(st_read(shp, query = sprintf("SELECT GEOID FROM \"%s\" WHERE STATEFP IN ('51', '24', '11')", lyr), quiet = TRUE), CRS_VA)
bg <- bg[lengths(st_intersects(bg, zone)) > 0, ]
box <- st_as_text(st_as_sfc(st_bbox(st_transform(st_as_sfc(st_bbox(bg)), 4326))))
out <- rbindlist(lapply(files, function(f) {
  cat("reading", f, "...\n")
  b <- st_read(f, wkt_filter = box, quiet = TRUE); if (!nrow(b)) return(NULL)
  b <- st_transform(st_make_valid(st_geometry(b)), CRS_VA)
  cen <- suppressWarnings(st_centroid(b)); k <- st_intersects(cen, bg); keep <- lengths(k) > 0
  xy <- st_coordinates(cen[keep])
  data.table(x = round(xy[, 1], 1), y = round(xy[, 2], 1), area_m2 = round(as.numeric(st_area(b[keep])), 1),
             GEOID = bg$GEOID[vapply(k[keep], `[`, 0L, 1)], file = basename(f))
}))
rep <- c(sprintf("Block groups within %d m of a located site: %d", REACH, nrow(bg)),
         sprintf("Buildings kept: %s (%s)", format(nrow(out), big.mark = ","), paste(sprintf("%s %s", names(table(out$file)), format(as.integer(table(out$file)), big.mark = ",")), collapse = "; ")),
         sprintf("Block groups with no building: %d", sum(!bg$GEOID %in% out$GEOID)),
         sprintf("Footprint area: median %.0f m2; over 2,000 m2: %.1f%% of buildings, %.0f%% of area", median(out$area_m2), 100 * mean(out$area_m2 > 2000), 100 * sum(out$area_m2[out$area_m2 > 2000]) / sum(out$area_m2)))
cat(rep, sep = "\n"); writeLines(rep, "build/va_buildings_report.txt")
fwrite(out[, .(x, y, area_m2, GEOID)], "build/va_buildings.csv")
