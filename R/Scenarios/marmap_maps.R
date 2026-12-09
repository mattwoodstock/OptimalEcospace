#####################################################
### Publication maps on NOAA bathymetry (marmap)   ###
###                                               ###
### Purpose: Draw artificial-structure cover and a ###
###  single structure (e.g. the SS United States)  ###
###  over 1 arc-minute ETOPO bathymetry from       ###
###  marmap::getNOAA.bathy(resolution = 1). Maps   ###
###  show Florida waters only.                     ###
###                                               ###
### Bathymetry: Inputs/NGoM/marmap_NGoM_1min_      ###
###  bathy.csv (downloaded once; fetched again     ###
###  with marmap if the file is missing).          ###
#####################################################

suppressMessages(library(marmap))

ssm_load_bathy <- function(repo_root) {
  f <- file.path(repo_root, "Inputs", "NGoM", "marmap_NGoM_1min_bathy.csv")
  if (file.exists(f)) return(as.bathy(read.csv(f)))
  b <- getNOAA.bathy(lon1 = -88.5, lon2 = -85.5, lat1 = 29, lat2 = 31, resolution = 1)
  xyz <- as.xyz(b); names(xyz) <- c("lon", "lat", "depth_m")
  write.csv(xyz, f, row.names = FALSE)
  b
}

ssm_cover_breaks <- c(0, 0.2, 0.4, 0.6, 0.8, 1)
ssm_cover_cols   <- adjustcolor(c("#fdd49e", "#fdbb84", "#fc8d59", "#e34a33", "#b30000"), alpha.f = 0.85)

# Panel (a): bathymetry, isobaths, coast, structure cover per model cell (east of xlim[1]) and the structure
ssm_region_map <- function(bathy, P, cover, xlim, ylim, wreck = NULL, main = "") {
  lon <- as.numeric(rownames(bathy)); lat <- as.numeric(colnames(bathy))
  b <- bathy[lon >= xlim[1] - 0.02 & lon <= xlim[2] + 0.02, lat >= ylim[1] - 0.02 & lat <= ylim[2] + 0.02]
  class(b) <- "bathy"
  sea  <- colorRampPalette(c("#2b5d8c", "#5b8fbf", "#9cc3e0", "#d7e9f5"))
  land <- colorRampPalette(c("#e8e4d8", "#cfc8b4"))
  plot(b, image = TRUE, land = TRUE, axes = TRUE, xlim = xlim, ylim = ylim, xaxs = "i", yaxs = "i",
       bpal = list(c(min(b), 0, sea(100)), c(0, max(b), land(20))),
       deep = c(-200, -100, -50, -20), shallow = c(-200, -100, -50, -20), step = c(0, 0, 0, 0),
       lwd = rep(0.5, 4), lty = rep(1, 4), col = rep("gray35", 4), drawlabels = rep(TRUE, 4),
       xlab = "Longitude", ylab = "Latitude", main = main)
  plot(b, deep = 0, shallow = 0, step = 0, lwd = 1, lty = 1, col = "gray20", add = TRUE)
  # structure cover of each model cell, inside the shown longitudes only
  cs <- terra::res(P$template)[1]
  xy <- terra::xyFromCell(P$template, seq_along(cover))
  show <- which(!is.na(cover) & cover > 0 & xy[, 1] - cs / 2 >= xlim[1] - 1e-9)
  cls <- cut(pmin(cover[show], 1), ssm_cover_breaks, labels = FALSE, include.lowest = TRUE)
  rect(xy[show, 1] - cs / 2, xy[show, 2] - cs / 2, xy[show, 1] + cs / 2, xy[show, 2] + cs / 2,
       col = ssm_cover_cols[cls], border = NA)
  if (!is.null(wreck)) {
    points(wreck$lon, wreck$lat, pch = 4, lwd = 2.5, cex = 1.6, col = "black")
    text(wreck$lon, wreck$lat, wreck$name, pos = 1, offset = 0.8, cex = 0.8, font = 2)
  }
  scaleBathy(b, deg = 0.2, x = "bottomleft", inset = 4, cex = 0.7)
  used <- sort(unique(cls))
  legend("bottomright", c(sprintf("Structure cover %d-%d%%", 100 * ssm_cover_breaks[used], 100 * ssm_cover_breaks[used + 1]),
                          "Isobaths: 20, 50, 100, 200 m"),
         fill = c(ssm_cover_cols[used], NA), border = c(ssm_cover_cols[used], NA), lty = c(rep(NA, length(used)), 1),
         col = c(rep(NA, length(used)), "gray35"), cex = 0.7, bg = "white", box.col = "gray70")
}

# Buffer of a length x beam rectangle (m) by h (m), as a polygon in metres around (0, 0)
ssm_buffer <- function(len, wid, h, n = 60) {
  if (h <= 0) return(cbind(c(-len, len, len, -len) / 2, c(-wid, -wid, wid, wid) / 2))
  a <- seq(0, pi / 2, length.out = n)
  corner <- function(cx, cy, a0) cbind(cx + h * cos(a + a0), cy + h * sin(a + a0))
  rbind(corner(len / 2, wid / 2, 0), corner(-len / 2, wid / 2, pi / 2),
        corner(-len / 2, -wid / 2, pi), corner(len / 2, -wid / 2, 3 * pi / 2))
}

# Panel (b): the structure's model cell with the hull and each halo radius drawn to scale
ssm_cell_zoom <- function(P, cell, spec, radii, covers = NULL, main = "") {
  cs <- terra::res(P$template)[1]
  c0 <- terra::xyFromCell(P$template, cell)
  m_lon <- 111320 * cos(c0[2] * pi / 180); m_lat <- 110574
  half <- c(cs * m_lon, cs * m_lat) / 2                       # cell half-size in metres
  cx <- (spec$lon - c0[1]) * m_lon; cy <- (spec$lat - c0[2]) * m_lat
  plot(NA, xlim = c(-half[1], half[1]) / 1000, ylim = c(-half[2], half[2]) / 1000, asp = 1, xaxs = "i", yaxs = "i",
       xlab = "km (east-west)", ylab = "km (north-south)", main = main)
  rect(-half[1] / 1000, -half[2] / 1000, half[1] / 1000, half[2] / 1000, col = "#d7e9f5", border = "gray30")
  pal <- c("#b30000", "#e34a33", "#fc8d59", "#fdbb84")
  rs <- sort(radii[radii > 0], decreasing = TRUE)
  for (k in seq_along(rs)) {
    pg <- ssm_buffer(spec$length_m, spec$beam_m, rs[k])
    polygon((pg[, 1] + cx) / 1000, (pg[, 2] + cy) / 1000, border = pal[min(k, length(pal))], lwd = 1.5,
            col = adjustcolor(pal[min(k, length(pal))], alpha.f = 0.12))
  }
  hull <- ssm_buffer(spec$length_m, spec$beam_m, 0)
  polygon((hull[, 1] + cx) / 1000, (hull[, 2] + cy) / 1000, col = "black", border = "black")
  lab <- sprintf("%s m%s", format(rs, big.mark = ","), if (is.null(covers)) "" else sprintf(" (cell cover %s)", covers[as.character(rs)]))
  legend("topright", c(sprintf("Hull %g x %g m", spec$length_m, spec$beam_m), lab),
         fill = c("black", adjustcolor(pal[seq_along(rs)], alpha.f = 0.3)), border = c("black", pal[seq_along(rs)]),
         cex = 0.7, bg = "white", box.col = "gray70", title = "Halo radius", title.cex = 0.7)
  mtext(sprintf("Model cell %.1f x %.1f km; hull orientation schematic", 2 * half[1] / 1000, 2 * half[2] / 1000),
        side = 1, line = 3.8, cex = 0.65, col = "gray30")
}

# Figure: (a) Florida waters with structure cover and the structure; (b) its cell with the halo radii
# problem_for(r): the model problem with every existing reef at halo radius r (cell cover in panel b
# is shown against the status quo with the same radius)
ssm_structure_figure <- function(P, spec, bathy, files, radii = c(unlist(spec$sensitivity_radii), spec$halo_m),
                                 problem_for = function(r) P) {
  e <- as.vector(terra::ext(P$template))
  xlim <- ls_map_xlim(P, "florida"); ylim <- e[3:4]
  cand <- ls_structure_candidate(P, spec)
  cell <- cand$install
  rs <- sort(unique(radii[radii > 0]))
  covers <- setNames(vapply(rs, function(r) {
    Pr <- problem_for(r)
    sprintf("%s -> %s", ls_pct(Pr$struct0[cell]), ls_pct(ls_structure_candidate(Pr, spec, "fixed", r)$layers$structure[cell]))
  }, ""), as.character(rs))
  for (f in files) {
    png(f, 2200, 950, res = 170)
    layout(matrix(1:2, 1), widths = c(1.65, 1))
    par(mar = c(4.5, 4.5, 2.5, 1))
    ssm_region_map(bathy, P, P$struct0, xlim, ylim, spec, sprintf("(a) Existing artificial structure and the %s", spec$name))
    par(mar = c(5, 4.5, 2.5, 1))
    ssm_cell_zoom(P, cell, spec, rs, covers, "(b) Its model cell and halo radii")
    dev.off()
  }
  invisible(covers)
}
