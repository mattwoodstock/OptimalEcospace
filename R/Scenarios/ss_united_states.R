#####################################################
### Scenario: sinking of the SS United States      ###
###                                               ###
### Runs the NGoM Ecospace model three times with  ###
### the Live Solver engine and compares them:      ###
###  1. status quo (existing reefs only)           ###
###  2. SS United States wreck, 500 m halo         ###
###  3. sensitivity: the solver's halo rule (halo  ###
###     grows with each neighbouring reef cell)    ###
###                                               ###
### Usage (from the repository root):              ###
###   Rscript R/Scenarios/ss_united_states.R       ###
###   [console path]                               ###
### Output: Outputs/NGoM/SS_United_States_<time>/  ###
###  and figures in docs/figures/ssus_*.png        ###
#####################################################

args <- commandArgs(trailingOnly = TRUE)
here <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f[1])) else file.path(getwd(), "R", "Scenarios")
})
repo_root <- normalizePath(file.path(here, "..", ".."), winslash = "/")
old_wd <- setwd(file.path(repo_root, "R", "LiveSolver"))
source("solver_engine.R")
setwd(old_wd)

# The wreck ----
# Okaloosa County deployment position (proposed; the as-built survey may differ slightly), sunk
# upright on 11 Nov 2026 in about 55 m (180 ft) with its upper decks about 18 m (60 ft) below the
# surface: 302 m (990 ft) long, 31 m (101.5 ft) beam, about 37 m of relief.
wreck <- list(lat = 30 + 7.148 / 60, lon = -(86 + 46.755 / 60), length_m = 302, beam_m = 31,
              relief_m = 37, halo_m = 500, cost_usd = 10.1e6)

cfg <- ls_default_config(repo_root)
if (length(args)) cfg$model$console_path <- normalizePath(args[1], winslash = "/", mustWork = TRUE)
cfg$search$dry_run <- FALSE
cfg$search$iterations <- 2
cfg$install$unit_footprint_m2 <- wreck$length_m * wreck$beam_m
cfg$install$unit_height_m     <- wreck$relief_m
cfg$install$unit_cost         <- wreck$cost_usd
cfg$install$max_batch_discount <- 0
if (!file.exists(cfg$model$console_path)) stop("Ecospace console not found: ", cfg$model$console_path)

S <- ls_new_session(cfg, repo_root)
P <- S$P
cell <- terra::cellFromXY(P$template, cbind(wreck$lon, wreck$lat))
if (is.na(cell) || is.na(P$depth[cell])) stop("The wreck position is not on a water cell of the model grid.")
rc <- terra::rowColFromCell(P$template, cell)
ls_log(S, sprintf("SS United States: cell %d (row %d, column %d), depth %.0f m, existing reef cover %.3f",
                  cell, rc[1], rc[2], P$depth[cell], P$struct0[cell]))

# Layers for one structure in `cell`: the solver's halo rule (rule = TRUE), or the wreck's own
# footprint plus a fixed halo, with natural habitat making room for the reef as in the solver
wreck_layers <- function(rule) {
  cand <- list(kind = "random", install = cell, modules = 1, decom = integer(0), install_cost = wreck$cost_usd,
               decom_cost = 0, budget_drawn = wreck$cost_usd, feasible = TRUE, note = "")
  L <- ls_apply_candidate(P, cand)
  if (!rule) {
    before <- P$struct0[cell]
    r0 <- sqrt(cfg$install$unit_footprint_m2 / pi)
    frac <- pi * (r0 + wreck$halo_m)^2 / P$cell_area_m2[cell]
    new <- ls_poisson_cover(before, frac, ls_num(cfg$install$max_reef_fraction, 1))
    L$structure[cell] <- new
    room0 <- max(1e-12, 1 - before)
    resc <- max(0, (room0 - (new - before)) / room0)
    for (h in names(L$habitats)) L$habitats[[h]][cell] <- P$hab0[[h]][cell] * resc
    L$metrics$mean_capacity <- new
  }
  cand$layers <- L
  cand
}
apply_orig <- ls_apply_candidate
ls_apply_candidate <- function(P, cand) if (!is.null(cand$layers)) cand$layers else apply_orig(P, cand)

runs <- list(
  list(run = "Run_0001_Status_Quo", kind = "baseline_none", cand = NULL),
  list(run = "Run_0002_SS_United_States", kind = "random", cand = wreck_layers(rule = FALSE)),
  list(run = "Run_0003_SS_United_States_solver_halo", kind = "random", cand = wreck_layers(rule = TRUE))
)
runs[[1]]$cand <- ls_generate_candidate(P, "baseline_none")
S$total_runs <- length(runs)
# The original Inputs maps and STConfig are put back even if a run fails or the script is interrupted
tryCatch(for (k in seq_along(runs)) {
  r <- runs[[k]]
  S$i <- k
  S$cands[[r$run]] <- r$cand
  job <- list(idx = k, run = r$run, kind = r$kind, cand = r$cand, run_dir = file.path(S$session_dir, r$run), started = Sys.time())
  if (!is.null(r$cand$layers)) ls_log(S, sprintf("%s: reef cover in the wreck cell %.3f -> %.3f", r$run, P$struct0[cell], r$cand$layers$structure[cell]))
  job <- ls_start_job(S, job)
  while (job$state == "running") { Sys.sleep(2); job <- ls_poll_job(S, job) }
  ls_finish_job(S, job)
}, finally = ls_close_session(S))

# Results ----
out <- S$session_dir
read_all <- function(run, pattern) {
  d <- ls_read_ewe_csv(file.path(out, run), pattern)
  if (is.null(d)) return(NULL)
  names(d)[1] <- "Year"
  d$Year <- suppressWarnings(as.numeric(as.character(d$Year)))
  d
}
last_n <- ls_num(cfg$search$eval_last_n, 5)
compare <- function(pattern) {
  base <- read_all(runs[[1]]$run, pattern)
  if (is.null(base)) return(NULL)
  rows <- which(base$Year >= max(base$Year, na.rm = TRUE) - (last_n - 1))
  res <- data.frame(group = names(base)[-1], status_quo = colMeans(base[rows, -1, drop = FALSE], na.rm = TRUE))
  for (r in runs[-1]) {
    d <- read_all(r$run, pattern)
    v <- colMeans(d[rows, -1, drop = FALSE], na.rm = TRUE)
    res[[r$run]] <- v
    res[[paste0(r$run, "_pct")]] <- ifelse(res$status_quo > 0, 100 * (v - res$status_quo) / res$status_quo, NA)
  }
  res$measure <- pattern
  res
}
tab <- rbind(compare("Annual_Average_Biomass"), compare("Annual_Average_Catch"))
write.csv(tab, file.path(out, "ssus_group_changes.csv"), row.names = FALSE)
write.csv(S$results, file.path(out, "ssus_objectives.csv"), row.names = FALSE)

figs <- file.path(repo_root, "docs", "figures")
dir.create(figs, recursive = TRUE, showWarnings = FALSE)
png_both <- function(name, w, h, expr) {
  for (f in c(file.path(out, name), file.path(figs, name))) { png(f, w, h, res = 150); expr(); dev.off() }
}
# Map: reef cover around the wreck, status quo vs Scenario 2
png_both("ssus_map.png", 1500, 700, function() {
  op <- par(mfrow = c(1, 2)); on.exit(par(op))
  ls_plot_layout(P, NULL, "Status quo: existing reef cover", show_eligible = FALSE)
  points(wreck$lon, wreck$lat, pch = 4, col = "#d62728", lwd = 2, cex = 1.4)
  ls_plot_layout(P, runs[[2]]$cand, "Scenario 2: SS United States", show_eligible = FALSE)
  points(wreck$lon, wreck$lat, pch = 4, col = "#d62728", lwd = 2, cex = 1.4)
})
# Percent change by group (Scenario 2, biomass and catch, groups that changed)
png_both("ssus_group_change.png", 1400, 1100, function() {
  b <- tab[tab$measure == "Annual_Average_Biomass", ]
  pc <- b[[paste0(runs[[2]]$run, "_pct")]]
  keep <- is.finite(pc) & abs(pc) > 1e-6
  b <- b[keep, ]; pc <- pc[keep]
  o <- order(pc); b <- b[o, ]; pc <- pc[o]
  if (length(pc) > 30) { sel <- c(head(seq_along(pc), 15), tail(seq_along(pc), 15)); b <- b[sel, ]; pc <- pc[sel] }
  par(mar = c(4, 13, 2, 1))
  barplot(pc, names.arg = b$group, horiz = TRUE, las = 1, cex.names = 0.7, border = NA,
          col = ifelse(pc > 0, "#2a78d6", "#eb6834"), xlab = "% change in biomass vs status quo (last 5 years)",
          main = "Scenario 2: change in biomass by functional group")
  abline(v = 0, col = "gray50", lty = 2)
})
# Red snapper adult biomass through time
png_both("ssus_red_snapper.png", 1400, 800, function() {
  ts <- lapply(runs, function(r) read_all(r$run, "Annual_Average_Biomass"))
  col <- grep("red snapper adult", tolower(names(ts[[1]])))[1]
  if (is.na(col)) return(invisible())
  yl <- range(unlist(lapply(ts, function(d) d[[col]])), na.rm = TRUE)
  plot(ts[[1]]$Year, ts[[1]][[col]], type = "l", lwd = 2, col = "gray30", ylim = yl, xlab = "Model year",
       ylab = "Red snapper (adult) biomass (t/km2)", main = "Red snapper adult biomass")
  d0 <- suppressWarnings(as.numeric(substr(P$layers$date[P$layers$name == cfg$layers$structure_layer][1], 1, 4)))
  if (is.finite(d0)) { abline(v = d0, col = "gray50", lty = 3); mtext("reef maps take effect", 3, 0.2, at = d0, cex = 0.7, col = "gray40") }
  lines(ts[[2]]$Year, ts[[2]][[col]], lwd = 2, col = "#2a78d6")
  lines(ts[[3]]$Year, ts[[3]][[col]], lwd = 2, lty = 2, col = "#eb6834")
  legend("topleft", c("Status quo", "Scenario 2: wreck, 500 m halo", "Sensitivity: solver halo rule"),
         col = c("gray30", "#2a78d6", "#eb6834"), lty = c(1, 1, 2), lwd = 2, bty = "n", cex = 0.8)
})
ls_log(S, sprintf("SS United States scenario finished. Results: %s", out))
cat("\nResults in", out, "\nFigures in", figs, "\n")
