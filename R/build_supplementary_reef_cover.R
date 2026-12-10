#####################################################
### Supplementary existing structure cover       ###
###                                               ###
### Purpose: Turn the positions of known           ###
###  artificial structures (private data, never   ###
###  committed) into the share of each Ecospace   ###
###  cell covered by structure halos, as the      ###
###  Florida reef baseline does with              ###
###  reeflocations.csv. Only the per-cell cover   ###
###  is written; no positions.                     ###
###                                               ###
### Usage (from the repository root):              ###
###   Rscript R/build_supplementary_reef_cover.R   ###
###     [path to the private workbook]             ###
### Input:  Inputs/private/*.xlsx (Station tab)    ###
### Output: Inputs/NGoM/Initial Base Mapps/        ###
###           structures_supplement_cover.asc      ###
#####################################################

args <- commandArgs(trailingOnly = TRUE)
f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
repo_root <- normalizePath(if (length(f)) file.path(dirname(f[1]), "..") else ".", winslash = "/")
old_wd <- setwd(file.path(repo_root, "R", "LiveSolver"))
source("solver_engine.R")
setwd(old_wd)

xlsx <- if (length(args)) args[1] else
  list.files(file.path(repo_root, "Inputs", "private"), "\\.xlsx$", full.names = TRUE, ignore.case = TRUE)[1]
if (is.na(xlsx) || !file.exists(xlsx)) stop("Structure workbook not found (expected in Inputs/private/).")

cfg <- ls_default_config(repo_root)
cfg$search$dry_run <- TRUE
P <- ls_build_problem(cfg, NULL, recover = FALSE)
fill_cols <- ls_num(cfg$layers$baseline_fill_cols, 19)

# Every artificial structure (not natural hard bottom), each position once
st <- as.data.frame(readxl::read_excel(xlsx, sheet = "Station"))
art <- st[st$HABITAT %in% c("Artificial Structure", "Artificial Reef") & !is.na(st$X) & !is.na(st$Y),
          c("X", "Y", "STRUCTURE NAME", "DEPTH (m)")]
art$X <- round(art$X, 5); art$Y <- round(art$Y, 5)
art <- art[!duplicated(art[, c("X", "Y")]), ]                # each position once (first record)
# Vertical side surface of each structure (type from its name; no relief recorded, so typical heights)
art$side_m2 <- ls_structure_side_m2(ifelse(is.na(art[["STRUCTURE NAME"]]), "", art[["STRUCTURE NAME"]]), "",
                                    NA, suppressWarnings(as.numeric(art[["DEPTH (m)"]])), NA)
# One map per halo radius: the main radius (the default file) and the sensitivity radii of the
# structure preset, since every existing reef takes the sensitivity radius in those runs
r0 <- ls_num(cfg$install$halo_base_m, 500)
radii <- sort(unique(c(r0, unlist(lapply(ls_structure_presets(), `[[`, "sensitivity_radii")))))
for (r in radii) {
  cov <- ls_halo_cover(art$X, art$Y, P$template, r, side_m2 = art$side_m2)
  vals <- as.vector(t(cov[nrow(cov):1, , drop = FALSE]))
  col <- (seq_along(vals) - 1) %% P$nc + 1
  vals[col > fill_cols] <- 0                       # the rest of the grid keeps reeflocations.csv
  vals[is.na(P$depth)] <- NA
  name <- if (r == r0) cfg$layers$baseline_zone_map else sub("\\.asc$", sprintf("_%gm.asc", r), cfg$layers$baseline_zone_map)
  out <- file.path(cfg$model$inputs_dir, "Initial Base Mapps", name)
  rr <- terra::rast(P$template); terra::values(rr) <- vals
  tmp <- file.path(tempdir(), basename(out))
  suppressWarnings(terra::writeRaster(rr, tmp, filetype = "AAIGrid", overwrite = TRUE, NAflag = -9999))
  file.copy(tmp, out, overwrite = TRUE)
  z <- vals[col <= fill_cols & !is.na(vals)]
  cat(sprintf("%g m halo: %d cells with structure, cover %.3f-%.3f -> %s\n", r, sum(z > 0), min(z[z > 0]), max(z), basename(out)))
}
