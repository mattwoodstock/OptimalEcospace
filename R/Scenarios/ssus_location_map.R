#####################################################
### SS United States: location map (no Ecospace)   ###
###                                               ###
### Draws Figure 1 of the scenario (marmap         ###
###  bathymetry, Florida waters) from the model    ###
###  inputs alone, and the README's status quo map.###
###                                               ###
### Usage (from the repository root):              ###
###   Rscript R/Scenarios/ssus_location_map.R      ###
#####################################################

f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
repo_root <- normalizePath(if (length(f)) file.path(dirname(f[1]), "..", "..") else ".", winslash = "/")
old_wd <- setwd(file.path(repo_root, "R", "LiveSolver")); source("solver_engine.R"); setwd(old_wd)
source(file.path(repo_root, "R", "Scenarios", "marmap_maps.R"))

cfg <- ls_default_config(repo_root)
cfg$search$dry_run <- TRUE
cfg$strategy$type <- "structure"
cfg$structure <- ls_structure_presets()[["SS United States"]]
P <- ls_build_problem(cfg, NULL, recover = FALSE)
bathy <- ssm_load_bathy(repo_root)
dir.create(file.path(repo_root, "docs", "figures"), showWarnings = FALSE)
problem_for <- function(r) { c2 <- cfg; c2$install$halo_base_m <- r; if (r == cfg$install$halo_base_m) P else ls_build_problem(c2, NULL, recover = FALSE) }
covers <- ssm_structure_figure(P, cfg$structure, bathy, file.path(repo_root, "docs", "figures", "ssus_map.png"), problem_for = problem_for)

png(file.path(repo_root, "docs", "images", "status_quo_reef_cover.png"), 1500, 950, res = 170)
par(mar = c(4.5, 4.5, 2.5, 1))
ssm_region_map(bathy, P, P$struct0, ls_map_xlim(P, "florida"), as.vector(terra::ext(P$template))[3:4],
               main = "Existing artificial-structure cover, Florida waters")
dev.off()
cat("Cell cover by halo radius:", paste(names(covers), covers, sep = " m: ", collapse = "; "), "\n")
