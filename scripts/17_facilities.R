# =============================================================================
# 17_facilities.R  --  open data center inventories for the app's "Existing facilities" page
# -----------------------------------------------------------------------------
# In : analysis/output/datasets_sites.csv   (analysis/03_compare_datasets.R: one row per site, with electricity and impacts)
# Out: data/facilities.rds                  the inventories whose licences allow the records to be shown, with their credit lines
# Only inventories listed in LICENCE are written. Add one here once its licence is confirmed to allow redistribution.
# =============================================================================
suppressPackageStartupMessages(library(data.table))
LICENCE <- list(
  "Atlas of Data Center Politics" = "Atlas of Data Center Politics, CC BY 4.0",
  "Epoch AI"                      = "Epoch AI, AI data centers, CC BY 4.0",
  "Kyars Data Center Atlas"       = "Kyars Data Center Atlas, CC BY 4.0",
  "PNNL IM3 (OpenStreetMap)"      = "PNNL IM3 data center atlas, from OpenStreetMap contributors, ODbL")
D <- fread("analysis/output/datasets_sites.csv")
left <- setdiff(unique(D$dataset), names(LICENCE))
if (length(left)) cat("Left out (licence not confirmed):", paste(left, collapse = "; "), "\n")
D <- D[dataset %in% names(LICENCE) & is.finite(lon) & is.finite(lat)]
keep <- c("dataset", "site", "lon", "lat", "status", "mw", "mw_basis", "operator_type", "size_class", "subrgn", "twh",
          "co2_kt_avg", "deaths_avg", "water_ML_avg", "co2_kt_nb", "deaths_nb", "water_ML_nb")
saveRDS(list(sites = as.data.frame(D[, intersect(keep, names(D)), with = FALSE]), licence = LICENCE, load_factor = 0.58, built = format(Sys.Date())),
        "data/facilities.rds", compress = "xz")
print(D[, .(sites = .N, with_mw = sum(!is.na(mw))), by = .(dataset, status)][order(dataset, status)])
cat(sprintf("data/facilities.rds: %d sites, %.2f MB\n", nrow(D), file.size("data/facilities.rds") / 1e6))
