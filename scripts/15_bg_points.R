# =============================================================================
# 15_bg_points.R  --  block-group population points for the Noise at a site page
# -----------------------------------------------------------------------------
# In : data-raw/cb_2023_us_bg_500k/   (01b: 2023 block-group boundaries)
#      build/bg_demog.csv             (06: ACS 2019-2023 population by block group)
# Out: data/bg_points.rds             list(x, y, pop, rad, source): interior point in the model's projection (m),
#                                     people, and the radius of a disc with the block group's land area (m)
# Usage: Rscript scripts/15_bg_points.R [path to another block-group .shp]
# =============================================================================
source(file.path(if (nzchar(Sys.getenv("USLOAD_ROOT"))) Sys.getenv("USLOAD_ROOT") else ".", "scripts/00_config.R"))
a <- commandArgs(trailingOnly = TRUE)
shp <- if (length(a)) a[1] else list.files(file.path(RAW, "cb_2023_us_bg_500k"), "\\.shp$", full.names = TRUE)[1]
assert(!is.na(shp) && file.exists(shp), "block-group boundaries missing: run scripts/01b_download_census.sh")
assert(file.exists(file.path(BUILD, "bg_demog.csv")), "build/bg_demog.csv missing: run scripts/06_blockgroups.R")
D <- fread(file.path(BUILD, "bg_demog.csv"), select = c("GEOID", "pop"), colClasses = list(character = "GEOID"))
bg <- st_read(shp, quiet = TRUE); bg <- bg[bg$GEOID %in% D$GEOID, ]
suppressMessages(sf_use_s2(FALSE))
bg <- st_transform(st_make_valid(bg), LCC)
land <- if ("ALAND" %in% names(bg)) as.numeric(bg$ALAND) else as.numeric(st_area(bg))      # land only, so lakes and bays hold no one
land[!is.finite(land) | land <= 0] <- as.numeric(st_area(bg))[!is.finite(land) | land <= 0]
xy <- st_coordinates(suppressWarnings(st_point_on_surface(st_geometry(bg))))
pop <- D$pop[match(bg$GEOID, D$GEOID)]; keep <- is.finite(pop) & pop > 0
out <- list(x = round(xy[keep, 1]), y = round(xy[keep, 2]), pop = as.integer(pop[keep]), rad = round(sqrt(land[keep] / pi)),
            source = "American Community Survey 2019-2023 (5-year) population; 2023 cartographic block groups")
saveRDS(out, file.path(DATA, "bg_points.rds"), compress = "xz")
msg("%d block groups, %.1f million people -> %s (%.1f MB)", sum(keep), sum(out$pop) / 1e6, file.path(DATA, "bg_points.rds"),
    file.size(file.path(DATA, "bg_points.rds")) / 1e6)
