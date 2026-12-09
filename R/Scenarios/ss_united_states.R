#####################################################
### Scenario: sinking of the SS United States      ###
###                                               ###
### Runs the NGoM Ecospace model three times with  ###
### the Live Solver engine and compares them:      ###
###  1. status quo (existing reefs only)           ###
###  2. SS United States wreck, 500 m halo         ###
###  3. sensitivity: halo radii of 5, 30 and       ###
###     1,000 m (one sense each), every reef at    ###
###     that radius, each with its own status quo  ###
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
source(file.path(repo_root, "R", "Scenarios", "marmap_maps.R"))

# The wreck: the Live Solver's "SS United States" preset (strategy "Add a specific structure").
# Runs the status quo and the wreck with its footprint plus a 500 m halo (Scenario 2), then for each
# sensitivity radius (5, 30 and 1,000 m: the range at which fish perceive a structure by hearing
# through particle motion, sight and hearing through sound pressure; see ls_structure_presets) a
# status quo with every reef at that radius and the wreck at that radius.
cfg <- ls_default_config(repo_root)
if (length(args)) cfg$model$console_path <- normalizePath(args[1], winslash = "/", mustWork = TRUE)
if (!file.exists(cfg$model$console_path)) stop("Ecospace console not found: ", cfg$model$console_path)
cfg$search$dry_run <- FALSE
cfg$strategy$type <- "structure"
cfg$display$map_area <- "florida"      # maps show Florida waters only
cfg$structure <- ls_structure_presets()[["SS United States"]]
wreck <- cfg$structure

S <- ls_run_session(cfg, repo_root)     # restores the Inputs maps when it ends, even after an error
P <- S$P
runs <- lapply(S$results$run, function(r) list(run = r, kind = S$results$kind[S$results$run == r], cand = S$cands[[r]]))
cell <- runs[[2]]$cand$install
# Each wreck run is compared with the status quo whose reefs have the same halo radius
sq_of <- function(r) {
  if (!identical(r$kind, "sensitivity")) return(runs[[1]]$run)
  hit <- Filter(function(q) identical(q$kind, "sensitivity_baseline") && isTRUE(all.equal(q$cand$halo_m, r$cand$base_m)), runs)
  if (length(hit)) hit[[1]]$run else NA_character_
}
wreck_runs <- Filter(function(r) r$kind %in% c("random", "sensitivity"), runs)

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
  for (r in wreck_runs) {
    d <- read_all(r$run, pattern); q <- read_all(sq_of(r), pattern)
    v <- colMeans(d[rows, -1, drop = FALSE], na.rm = TRUE)
    b0 <- colMeans(q[rows, -1, drop = FALSE], na.rm = TRUE)
    res[[r$run]] <- v
    res[[paste0(r$run, "_pct")]] <- ifelse(b0 > 0, 100 * (v - b0) / b0, NA)
  }
  res$measure <- pattern
  res
}
tab <- rbind(compare("Annual_Average_Biomass"), compare("Annual_Average_Catch"))
write.csv(tab, file.path(out, "ssus_group_changes.csv"), row.names = FALSE)

figs <- file.path(repo_root, "docs", "figures")
dir.create(figs, recursive = TRUE, showWarnings = FALSE)
png_both <- function(name, w, h, expr) {
  for (f in c(file.path(out, name), file.path(figs, name))) { png(f, w, h, res = 150); expr(); dev.off() }
}
# Figure 1: marmap bathymetry (1 arc-minute), Florida waters, and the wreck's cell with its halo radii
ssm_structure_figure(P, wreck, ssm_load_bathy(repo_root), c(file.path(out, "ssus_map.png"), file.path(figs, "ssus_map.png")),
                     problem_for = function(r) ls_structure_problem(S, r))
# Metrics for every run (mean of the last N years, % change vs the status quo): biomass and catch of
# each federally managed reef fish (all life stages) and their totals, fishery revenue, and the
# biodiversity of the whole community's biomass (Shannon H', Pielou evenness J', Simpson 1 - sum p^2)
fed <- ls_fed_species
last_mean <- function(run, pattern) {
  d <- read_all(run, pattern)
  if (is.null(d)) return(NULL)
  rows <- which(d$Year >= max(d$Year, na.rm = TRUE) - (last_n - 1))
  colMeans(d[rows, -1, drop = FALSE], na.rm = TRUE)
}
metrics <- function(run) {
  b <- last_mean(run, "Annual_Average_Biomass"); k <- last_mean(run, "Annual_Average_Catch")
  sp <- function(v, s) if (is.null(v)) NA_real_ else sum(v[grepl(s, tolower(names(v)), fixed = TRUE)], na.rm = TRUE)
  p <- b[is.finite(b) & b > 0]; p <- p / sum(p)
  H <- -sum(p * log(p))
  c(setNames(vapply(fed, function(s) sp(b, s), numeric(1)), paste(fed, "biomass")),
    setNames(vapply(fed, function(s) sp(k, s), numeric(1)), paste(fed, "catch")),
    "Federally managed reef fish biomass" = sum(vapply(fed, function(s) sp(b, s), numeric(1))),
    "Federally managed reef fish catch"   = sum(vapply(fed, function(s) sp(k, s), numeric(1))),
    "Fishery revenue" = S$results$Total_Revenue[S$results$run == run][1],
    "Shannon diversity (H')" = H, "Evenness (Pielou J')" = H / log(length(p)), "Simpson diversity (1 - D)" = 1 - sum(p^2))
}
M <- sapply(runs, function(r) metrics(r$run)); colnames(M) <- vapply(runs, `[[`, "", "run")
pctM <- sapply(wreck_runs, function(r) 100 * (M[, r$run] - M[, sq_of(r)]) / M[, sq_of(r)])
colnames(pctM) <- vapply(wreck_runs, `[[`, "", "run")
pctM[!is.finite(pctM)] <- NA
write.csv(data.frame(metric = rownames(M), M, pctM, check.names = FALSE, row.names = NULL),
          file.path(out, "ssus_metrics.csv"), row.names = FALSE)
run_label <- function(r) if (identical(r$cand$halo, "rule")) "Module\nrule" else paste0(format(r$cand$halo_m, big.mark = ","), " m")
ws <- wreck_runs
ord <- order(vapply(ws, function(r) if (identical(r$cand$halo, "rule")) Inf else ls_num(r$cand$halo_m), numeric(1)))

# Figure 2: change in biomass of every functional group (Scenario 2); federally managed reef fish marked
png_both("ssus_group_change.png", 1400, 1100, function() {
  b <- tab[tab$measure == "Annual_Average_Biomass", ]
  pc <- b[[paste0(runs[[2]]$run, "_pct")]]
  keep <- is.finite(pc) & abs(pc) > 1e-6
  b <- b[keep, ]; pc <- pc[keep]
  o <- order(pc); b <- b[o, ]; pc <- pc[o]
  if (length(pc) > 30) { sel <- c(head(seq_along(pc), 15), tail(seq_along(pc), 15)); b <- b[sel, ]; pc <- pc[sel] }
  is_fed <- vapply(tolower(b$group), function(g) any(vapply(fed, function(s) grepl(s, g, fixed = TRUE), logical(1))), logical(1))
  par(mar = c(4, 13, 2, 1))
  bp <- barplot(pc, names.arg = ifelse(is_fed, paste0(b$group, " *"), b$group), horiz = TRUE, las = 1, cex.names = 0.7,
                border = NA, col = ifelse(pc > 0, "#2a78d6", "#eb6834"),
                xlab = "% change in biomass vs status quo (last 5 years)", main = "Scenario 2: change in biomass by functional group")
  abline(v = 0, col = "gray50", lty = 2)
  mtext("* federally managed reef fish", side = 1, line = 2.8, adj = 1, cex = 0.7, col = "gray30")
})

# Figure 3: percent change of every metric (rows) for each halo radius (columns)
png_both("ssus_metrics.png", 1500, 1500, function() {
  X <- pctM[, ord, drop = FALSE]
  labs <- vapply(ws[ord], run_label, "")
  lim <- max(abs(X), 1e-9, na.rm = TRUE)
  pal <- colorRampPalette(c("#b2182b", "#ef8a62", "#fddbc7", "#f7f7f7", "#d1e5f0", "#67a9cf", "#2166ac"))(101)
  idx <- function(v) pmin(101, pmax(1, round((v / lim + 1) * 50) + 1))
  nr <- nrow(X); nc <- ncol(X)
  par(mar = c(1, 17, 7, 2))
  plot(NA, xlim = c(0.5, nc + 0.5), ylim = c(nr + 0.5, 0.5), xaxt = "n", yaxt = "n", xlab = "", ylab = "", bty = "n")
  title("Change from the status quo (%), last 5 model years", line = 5)
  for (r in seq_len(nr)) for (c in seq_len(nc)) {
    v <- X[r, c]
    rect(c - 0.5, r - 0.5, c + 0.5, r + 0.5, col = if (is.na(v)) "gray90" else pal[idx(v)], border = "white")
    text(c, r, if (is.na(v)) "-" else formatC(v, format = "fg", digits = 2), cex = 0.6)
  }
  axis(3, at = seq_len(nc), labels = labs, tick = FALSE, cex.axis = 0.75, line = -0.8, padj = 0)
  axis(2, at = seq_len(nr), labels = rownames(X), las = 1, tick = FALSE, cex.axis = 0.7)
  abline(h = c(8.5, 16.5, 19.5), col = "gray40", lwd = 1)
  mtext("Halo radius around the wreck", side = 3, line = 2.6, cex = 0.85)
})
cat("\nWreck cell", cell, "reef cover (status quo with the same reef halo -> with the wreck):",
    paste(vapply(wreck_runs, function(r) {
      q <- Filter(function(x) x$run == sq_of(r), runs)[[1]]
      sprintf("%s %.3f -> %.3f", if (identical(r$cand$halo, "rule")) "module rule" else paste0(r$cand$halo_m, " m"),
              if (is.null(q$cand$layers)) P$struct0[cell] else q$cand$layers$structure[cell], r$cand$layers$structure[cell])
    }, ""), collapse = "; "), "\n")
cat("Results in", out, "\nFigures in", figs, "\n")
