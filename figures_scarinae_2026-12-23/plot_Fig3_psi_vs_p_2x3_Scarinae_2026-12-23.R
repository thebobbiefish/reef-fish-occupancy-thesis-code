# =====================================================================
# plot_Fig3_psi_vs_p_2x3_Scarinae_2026-12-23.R
# Copy of plot_Fig3_psi_vs_p_2x3_v2_2026-12-08.R; only change: panel (b) title and
# legend label Scaridae -> Scarinae (display labels only). Original untouched.
# Manuscript Fig. 3, landscape 2 x 3 grid, version 2 (2026-12-08).
# Plain text, CRLF line endings (Notepad++).  New file; the earlier
# plot_Fig3_psi_vs_p_2x3_2026-12-08.R (rev5.12) is untouched.
#
# CHANGE FROM THE rev5.12 VERSION
#   Panels a-e: the filled / open distinction is dropped.  Every species x
#   region combination is drawn with the same filled circle, coloured by
#   family.  The legend no longer has "recorded at >= 5 sites, no boundary
#   estimate" or "all other combinations".
#   Panel f (family averages compared) is unchanged: large family symbols =
#   family MEDIAN psi and p over all of the family's combinations (same
#   medians as Table 3), bars = interquartile range (R quantile type 7),
#   faint points = all combinations.
#
# DATA (same as the original Fig. 3): 395 species x region combinations
#   from the original thesis fits: Acanthuridae 156, Scaridae 77,
#   Holocentridae 67, Carangidae 58, Lutjanidae 37.
#   Copied from ../fig23_landscape_2026-12-08/fig3_data_species_region_psi_p.csv
#
# INPUT (same folder): fig3_data_species_region_psi_p.csv
# OUTPUT: output/Fig3_psi_vs_p_2x3_v2_2026-12-08.png (300 dpi) and .pdf
# RUN:  Rscript plot_Fig3_psi_vs_p_2x3_v2_2026-12-08.R   (needs ggplot2, patchwork)
# =====================================================================
library(ggplot2)
library(patchwork)

script_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)),
                       error = function(e) getwd())
DATA_FILE <- file.path(script_dir, "fig3_data_species_region_psi_p.csv")
OUT_DIR   <- file.path(script_dir, "output")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
FAMILIES  <- c("Acanthuridae", "Scaridae", "Holocentridae", "Carangidae", "Lutjanidae")
OKABE_ITO <- c(Acanthuridae = "#009E73", Scaridae = "#E69F00",
               Holocentridae = "#56B4E9", Carangidae = "#CC79A7",
               Lutjanidae = "#D55E00")
SHAPES    <- c(Acanthuridae = 21, Scaridae = 24, Holocentridae = 22,
               Carangidae = 23, Lutjanidae = 25)   # circle, triangle, square, diamond, inverted triangle
W_IN <- 9.0; H_IN <- 5.6; DPI <- 300

d <- read.csv(DATA_FILE, stringsAsFactors = FALSE)
d$FAMILY <- factor(d$FAMILY, levels = FAMILIES)
cat("Combinations:", nrow(d), "\n"); print(table(d$FAMILY))

q <- function(x, pr) as.numeric(quantile(x, pr, type = 7))
med <- do.call(rbind, lapply(FAMILIES, function(f) {
  x <- d[d$FAMILY == f, ]
  data.frame(FAMILY = f, n = nrow(x),
             psi_med = median(x$psi), psi_lo = q(x$psi, .25), psi_hi = q(x$psi, .75),
             p_med = median(x$p),     p_lo = q(x$p, .25),     p_hi = q(x$p, .75))
}))
med$FAMILY <- factor(med$FAMILY, levels = FAMILIES)
print(round(med[, -1], 2))

ncomb <- table(d$FAMILY)
# Display labels only (2026-12-23): Scaridae -> Scarinae. Data keys unchanged.
LABELS <- FAMILIES; LABELS[LABELS == "Scaridae"] <- "Scarinae"
lev <- c(sprintf("(%s)  %s (n = %d)", letters[1:5], LABELS, ncomb[FAMILIES]),
         "(f)  Family medians compared")
d$panel <- factor(sprintf("(%s)  %s (n = %d)", letters[as.integer(d$FAMILY)], LABELS[as.integer(d$FAMILY)],
                          ncomb[as.character(d$FAMILY)]), levels = lev)
bg  <- d; bg$panel <- factor(lev[6], levels = lev)
med$panel <- factor(lev[6], levels = lev)

p <- ggplot() +
  # panels a-e: one symbol style for all combinations
  geom_point(data = d, aes(p, psi, colour = FAMILY), shape = 16, size = 2.3, alpha = 0.85) +
  # panel f: faint points, then family medians with IQR bars (unchanged)
  geom_point(data = bg, aes(p, psi, colour = FAMILY), shape = 16, size = 1.2, alpha = 0.22) +
  geom_segment(data = med, aes(x = p_lo, xend = p_hi, y = psi_med, yend = psi_med, colour = FAMILY),
               linewidth = 1.0) +
  geom_segment(data = med, aes(x = p_med, xend = p_med, y = psi_lo, yend = psi_hi, colour = FAMILY),
               linewidth = 1.0) +
  geom_point(data = med, aes(p_med, psi_med, fill = FAMILY, shape = FAMILY), colour = "black",
             size = 3.6, stroke = 0.7) +
  facet_wrap(~panel, ncol = 3) +
  scale_colour_manual(values = OKABE_ITO, name = NULL, breaks = FAMILIES) +
  scale_fill_manual(values = OKABE_ITO, name = NULL, breaks = FAMILIES) +
  scale_shape_manual(values = SHAPES, name = NULL, breaks = FAMILIES) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2), expand = c(0.03, 0),
                     labels = function(x) sprintf("%.1f", x)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2), expand = c(0.03, 0),
                     labels = function(x) sprintf("%.1f", x)) +
  labs(x = "Detection probability (p)",
       y = "Occupancy probability (\u03c8)") +
  theme_classic(base_size = 12) +
  theme(axis.text = element_text(colour = "black", size = 11),
        axis.title = element_text(size = 12),
        strip.text = element_text(size = 12, face = "bold", hjust = 0),
        strip.background = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.6),
        axis.line = element_blank(),
        panel.spacing = unit(1.4, "lines"),
        legend.position = "bottom",
        plot.margin = margin(4, 8, 2, 4)) +
  guides(colour = "none", shape = "none", fill = "none")

# manual legend under the figure: family colours with their panel-f symbol,
# plus the key for the family median
leg <- data.frame(x = c(0.02, 0.215, 0.43, 0.65, 0.84), lab = LABELS, fam = FAMILIES)
key <- ggplot() +
  geom_point(data = leg, aes(x, 1, fill = fam, shape = fam), colour = "black", size = 3.6, stroke = 0.7) +
  geom_text(data = leg, aes(x + 0.013, 1, label = lab), hjust = 0, size = 3.9) +
  geom_point(aes(0.02, 0), shape = 16, size = 3.2, colour = "grey30") +
  geom_text(aes(0.033, 0), label = "one species \u00d7 region combination (panels a\u2013e)", hjust = 0, size = 3.9) +
  geom_point(aes(0.50, 0), shape = 23, size = 3.6, stroke = 0.7, colour = "black", fill = "grey70") +
  geom_text(aes(0.513, 0), label = "family median (bars: IQR)", hjust = 0, size = 3.9) +
  scale_fill_manual(values = OKABE_ITO) +
  scale_shape_manual(values = SHAPES) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.7, 1.7), expand = c(0, 0)) +
  theme_void() + theme(legend.position = "none", plot.margin = margin(0, 8, 2, 4))

final <- p / key + plot_layout(heights = c(1, 0.11))
ggsave(file.path(OUT_DIR, "Fig3_psi_vs_p_2x3_Scarinae_2026-12-23.png"), final,
       width = W_IN, height = H_IN, dpi = DPI, bg = "white")
ggsave(file.path(OUT_DIR, "Fig3_psi_vs_p_2x3_Scarinae_2026-12-23.pdf"), final,
       width = W_IN, height = H_IN, device = cairo_pdf)
cat("Done.\n")
