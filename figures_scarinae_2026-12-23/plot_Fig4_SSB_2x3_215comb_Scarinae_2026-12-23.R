# =====================================================================
# plot_Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.R
# Same script as plot_Fig4_SSB_2x3_v2_rev517c (215 combinations); only the parrotfish
# label changed from Scaridae to Scarinae (panel b title). Panel f uses the
# abbreviation "Scar.", which is unchanged.
# Manuscript Fig. 4, landscape 2 x 3 grid, version 2 (2026-12-08): cleaned up.
# Plain text, CRLF line endings (Notepad++).  New file; Fig. 4 v1
# (plot_Fig4_SSB_2x3_2026-12-08.R) is untouched.
#
# CHANGES FROM v1
#   panel f : now the same bar style as panels a-e.  Each family's TOTAL SSB
#             pooled across the five regions, grey bar = uncorrected
#             (NOAA-CREP design), coloured bar = occupancy-corrected
#             (all-site psi, Eq. 12), with 95% bootstrap percentile CIs.
#             Families on the x axis.  Title "(f) All regions combined".
#             Data: fig4_v2_data_family_pooled_SSB.csv (bootstrap_aggregate_SSB.csv,
#             set excluding_flagged_212, level family_pooled_all_regions).
#   legend  : one row, two keys only: grey = Uncorrected (NOAA-CREP design),
#             coloured = Occupancy-corrected.
#   layout  : one shared y-axis title on the left of the whole figure;
#             region labels horizontal and abbreviated (MARI, AMSM);
#             fewer log ticks (powers of 10); even panel spacing.
#   panels a-e: unchanged content (family x region bars with 95% bootstrap CIs,
#             each panel its own log y range, as in the original Fig. 4).
#
# OUTPUT: output/Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.png (300 dpi), .pdf
# RUN:  Rscript plot_Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.R  (needs ggplot2, patchwork)
# =====================================================================
library(ggplot2)
library(patchwork)

script_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),
                       error = function(e) getwd())
AGG_FILE  <- file.path(script_dir, "fig4_data_family_region_SSB.csv")
POOL_FILE <- file.path(script_dir, "fig4_v2_data_family_pooled_SSB.csv")
OUT_DIR   <- file.path(script_dir, "output")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
FAMILIES  <- c("Acanthuridae", "Scarinae", "Holocentridae", "Carangidae", "Lutjanidae")
OKABE_ITO <- c(Acanthuridae = "#009E73", Scarinae = "#E69F00",
               Holocentridae = "#56B4E9", Carangidae = "#CC79A7",
               Lutjanidae = "#D55E00")
REGIONS   <- c("MHI", "NWHI", "MARI", "PRIA", "SAMOA")
REG_LAB   <- c(MHI = "MHI", NWHI = "NWHI", MARI = "MARI", PRIA = "PRIA", SAMOA = "AMSM")
# panel f: family names on two lines (horizontal text, no overlap)
FAM_LAB   <- c(Acanthuridae = "Acan.", Scarinae = "Scar.",
               Holocentridae = "Holo.", Carangidae = "Cara.",
               Lutjanidae = "Lutj.")
W_IN <- 9.0; H_IN <- 5.6; DPI <- 300

a <- read.csv(AGG_FILE, stringsAsFactors = FALSE)
pool <- read.csv(POOL_FILE, stringsAsFactors = FALSE)
a$family[a$family == "Scaridae"] <- "Scarinae"
pool$family[pool$family == "Scaridae"] <- "Scarinae"

base_theme <- theme_classic(base_size = 12) +
  theme(axis.text = element_text(colour = "black", size = 11),
        plot.title = element_text(size = 12, face = "bold", hjust = 0),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.6),
        axis.line = element_blank(),
        legend.position = "none",
        plot.margin = margin(4, 8, 4, 4))

fmt_t <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
pow10_breaks <- function(lim) 10^(ceiling(log10(lim[1])):floor(log10(lim[2])))

# grouped bars: u, c are data frames (one row per x category) with point_t, ci_lo_t, ci_hi_t
grouped_bars <- function(u, c, fills, title, xlabels) {
  yl <- range(c(u$ci_lo_t, u$ci_hi_t, c$ci_lo_t, c$ci_hi_t, u$point_t, c$point_t)) * c(0.5, 1.6)
  x  <- seq_len(nrow(u))
  bars <- data.frame(xmin = c(x - 0.38, x + 0.02), xmax = c(x - 0.02, x + 0.38),
                     ymax = c(u$point_t, c$point_t),
                     kind = rep(c("U", "C"), each = length(x)))
  ci <- data.frame(x = c(x - 0.2, x + 0.2), lo = c(u$ci_lo_t, c$ci_lo_t), hi = c(u$ci_hi_t, c$ci_hi_t))
  ggplot() +
    geom_rect(data = bars, aes(xmin = xmin, xmax = xmax, ymin = yl[1], ymax = ymax, fill = kind),
              colour = "black", linewidth = 0.4) +
    geom_errorbar(data = ci, aes(x = x, ymin = lo, ymax = hi), width = 0.14, linewidth = 0.5) +
    scale_fill_manual(values = c(U = "grey85", C = fills)) +
    scale_x_continuous(breaks = x, labels = xlabels, limits = c(0.5, length(x) + 0.5)) +
    scale_y_log10(limits = yl, breaks = pow10_breaks(yl), labels = fmt_t) +
    labs(title = title, x = NULL, y = NULL) +
    base_theme
}

# ---------- panels a-e: one family each, bars by region ----------
fam_panel <- function(f, letter) {
  g <- a[a$family == f, ]
  u <- g[g$measure == "uncorrected", ];           u <- u[match(REGIONS, u$region), ]
  c <- g[g$measure == "occupancy_allsite_psi", ]; c <- c[match(REGIONS, c$region), ]
  n <- sum(u$n_species_region)
  p <- grouped_bars(u, c, OKABE_ITO[[f]], sprintf("(%s)  %s (n = %d)", letter, f, n), REG_LAB[REGIONS])
  p + scale_x_continuous(breaks = seq_along(REGIONS), labels = REG_LAB[REGIONS],
                         limits = c(0.5, 5.5), guide = guide_axis(n.dodge = 2))
}
panels <- lapply(1:5, function(i) fam_panel(FAMILIES[i], letters[i]))

# ---------- panel f: family totals pooled across all regions ----------
pu <- pool[pool$measure == "uncorrected", ];           pu <- pu[match(FAMILIES, pu$family), ]
pc <- pool[pool$measure == "occupancy_allsite_psi", ]; pc <- pc[match(FAMILIES, pc$family), ]
cat("Panel f: family totals pooled across all regions (tonnes)\n")
print(data.frame(family = FAMILIES,
                 uncorrected = round(pu$point_t, 1), u_lo = round(pu$ci_lo_t, 1), u_hi = round(pu$ci_hi_t, 1),
                 corrected = round(pc$point_t, 1), c_lo = round(pc$ci_lo_t, 1), c_hi = round(pc$ci_hi_t, 1)))
# corrected bars: each bar in its own family colour -> draw bars one family at a time
xf <- seq_along(FAMILIES)
ylf <- range(c(pu$ci_lo_t, pu$ci_hi_t, pc$ci_lo_t, pc$ci_hi_t, pu$point_t, pc$point_t)) * c(0.5, 1.6)
fb <- data.frame(xmin = c(xf - 0.38, xf + 0.02), xmax = c(xf - 0.02, xf + 0.38),
                 ymax = c(pu$point_t, pc$point_t),
                 fill = c(rep("grey85", 5), unname(OKABE_ITO[FAMILIES])))
fci <- data.frame(x = c(xf - 0.2, xf + 0.2), lo = c(pu$ci_lo_t, pc$ci_lo_t), hi = c(pu$ci_hi_t, pc$ci_hi_t))
pf <- ggplot() +
  geom_rect(data = fb, aes(xmin = xmin, xmax = xmax, ymin = ylf[1], ymax = ymax),
            fill = fb$fill, colour = "black", linewidth = 0.4) +
  geom_errorbar(data = fci, aes(x = x, ymin = lo, ymax = hi), width = 0.14, linewidth = 0.5) +
  scale_x_continuous(breaks = xf, labels = FAM_LAB[FAMILIES], limits = c(0.5, 5.5)) +
  scale_y_log10(limits = ylf, breaks = pow10_breaks(ylf), labels = fmt_t) +
  labs(title = "(f)  All regions combined", x = NULL, y = NULL) +
  base_theme

# ---------- shared y-axis title (left of the whole figure) ----------
ylab <- ggplot() +
  annotate("text", x = 0.5, y = 0.5, label = "Standing stock biomass (t, log scale)",
           angle = 90, size = 12 / .pt) +
  theme_void() + theme(plot.margin = margin(0, 0, 0, 2))

# ---------- one-row legend ----------
key <- ggplot() +
  annotate("rect", xmin = 0.270, xmax = 0.295, ymin = -0.30, ymax = 0.30,
           fill = "grey85", colour = "black", linewidth = 0.4) +
  annotate("text", x = 0.303, y = 0, label = "Uncorrected (NOAA-CREP design)", hjust = 0, size = 11 / .pt) +
  annotate("rect", xmin = 0.600, xmax = 0.625, ymin = -0.30, ymax = 0.30,
           fill = "grey55", colour = "black", linewidth = 0.4) +
  annotate("text", x = 0.633, y = 0, label = "Occupancy-corrected", hjust = 0, size = 11 / .pt) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.6, 0.6), expand = c(0, 0)) +
  theme_void() + theme(plot.margin = margin(0, 0, 2, 0))

grid <- ylab | wrap_plots(c(panels, list(pf)), ncol = 3, nrow = 2)
grid <- grid + plot_layout(widths = c(0.035, 1))
final <- grid / key + plot_layout(heights = c(1, 0.06))
ggsave(file.path(OUT_DIR, "Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.png"), final,
       width = W_IN, height = H_IN, dpi = DPI, bg = "white")
ggsave(file.path(OUT_DIR, "Fig4_SSB_2x3_215comb_Scarinae_2026-12-23.pdf"), final,
       width = W_IN, height = H_IN, device = cairo_pdf)
cat("Done.\n")
