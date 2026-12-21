###############################################################################
# r06_figure1_ternary_map_barplots.R
# author: Daniel Graeber, Alexander Bartusch
# last change: 16.12.2026 (revision 1, Science Advances aeh5021; replaces
#   r_02_ternary_plots_SRP_results_paper_redfield.R)
#
# Description:
#   Figure 1 of the manuscript:
#   a) ternary plot of the Redfield-normalized shares of reactive organic carbon
#      (rOC), reactive nitrogen (rN) and reactive phosphorus (rP) of all catchments at
#      the weighted-mean OC reactivity factor of 10.08 %, coloured by depletion class;
#      50/90/95 % confidence envelopes at 10.08 % and 95 % envelopes at 4 % (moorland
#      rivers) and 18.5 % (agricultural rivers) (Stutter et al. 2018)
#   b) map of the depletion classes at 10.08 %
#   c) percentage of catchments per depletion class at 10.08 % (bars), with the range
#      over 4, 10.08 and 18.5 % (whiskers, circles), globally and per region
#
#   Abbreviations: OC = organic carbon; rOC = OC x reactivity factor; rN = dissolved
#   inorganic nitrogen (DIN); rP = soluble reactive phosphorus (SRP); RFR = Redfield
#   ratio (molar C:N:P = 106:16:1).
#   rfr_normalize() and classify_depletion() are identical to
#   r04_ternary_plots_varying_OC_bioavailability.R.
#   Regions: first digit of HYBAS_ID (HydroBASINS continent code):
#   1 = Africa, 2 = Europe, 3 = Asia, 6 = South America, 7 or 8 = North America.
#
# INPUT:
#   ../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv
#     (written by p_17, or downloaded from Zenodo: https://doi.org/10.5281/zenodo.25328356)
#   ../output_data/catchment_centroids.csv (written by p_13_filter_wq_data_HYBAS_CNP_available.ipynb, or from Zenodo)
#   optional check: ../output_data/percentage_depletion_zones_sensitivity_reactivity_factor.csv
#     (written by r04)
#
# OUTPUT:
#   ../figures/figure1_ternary_map_barplots.png / .pdf
#   ../output_data/depletion_class_percent_by_region_rOC_bounds.csv
#
# Run from the R folder: cd R && Rscript r06_figure1_ternary_map_barplots.R
#   R packages: tidyverse, ggtern, maps, cowplot
###############################################################################

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggtern)
  library(maps)
  library(cowplot)
})
if (!interactive()) pdf(NULL)

in_file   <- "../output_data/input_ML_learning/median_cnp_export_abs_conc_and_rfr_and_basin_feat.csv"
cent_file <- "../output_data/catchment_centroids.csv"
r04_csv   <- "../output_data/percentage_depletion_zones_sensitivity_reactivity_factor.csv"
out_dir   <- "../figures"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# --- constants (as in r04) ---------------------------------------------
reactivity_factor_input <- 10.08
c_gmol <- 12.01; n_gmol <- 14.01; p_gmol <- 30.97
c_imbal_eq_rfr <- function(cmol,nmol,pmol) (cmol / 106) / ((cmol / 106) + (nmol / 16) + (pmol))
n_imbal_eq_rfr <- function(cmol,nmol,pmol) (nmol / 16) / ((cmol / 106) + (nmol / 16) + (pmol))
p_imbal_eq_rfr <- function(cmol,nmol,pmol) pmol / ((cmol / 106) + (nmol / 16) + (pmol))

rfr_normalize <- function(data, factor_percent) {
  data %>%
    mutate(median_DOC_TOC = median_DOC_TOC_bioav / reactivity_factor_input * factor_percent) %>%
    mutate(docb_mol = median_DOC_TOC / c_gmol) %>%
    mutate(nreact_mol = median_DIN / n_gmol) %>%
    mutate(srp_mol = median_SRP / p_gmol) %>%
    mutate(c_imbal = c_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol)) %>%
    mutate(n_imbal = n_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol)) %>%
    mutate(p_imbal = p_imbal_eq_rfr(cmol = docb_mol, nmol = nreact_mol, pmol = srp_mol))
}

classify_depletion <- function(data) {
  data %>%
    mutate(depletion = ifelse(p_imbal<=0.2 & c_imbal>=0.6 & n_imbal<=0.20, "rP & rN",
                              ifelse(p_imbal<=0.2 & c_imbal <= 0.8 & c_imbal >= 0.2 & n_imbal >=0.2, "rP",
                                     ifelse(p_imbal<=0.2 & c_imbal <= 0.2 & n_imbal >=0.6,"rP & rOC",
                                            ifelse(p_imbal<0.8 & c_imbal<=0.2 & n_imbal <=0.8 & n_imbal >=0.2,"rOC",
                                                   ifelse(p_imbal>=0.6 & c_imbal <= 0.2 & n_imbal <=0.2, "rOC & rN",
                                                          ifelse(p_imbal>=0.2 & p_imbal<=0.8 & c_imbal >= 0.2 & n_imbal <=0.2, "rN",
                                                                 ifelse(p_imbal<=0.6 & p_imbal >=0.2 & c_imbal <=0.6 & c_imbal>=0.2 & n_imbal <=0.6 & n_imbal >=0.2, "none",NA))))))))
}

# colours as r_02 (my_colors2); class order as in published Fig. 1c
my_colors2 <- c("rP & rN" = "#e6ab02", "rP" = "#66a61e", "rP & rOC" = "#7570b3",
                "rOC" = "#d95f02", "rOC & rN" = "#1b9e77", "rN" = "#a6761d", "none" = "#e7298a")
class_order <- c("rP & rN", "rN", "rOC & rN", "rP", "none", "rOC", "rP & rOC")

factors <- c(lower = 4, central = 10.08, upper = 18.5)
factor_lab <- c(lower = "4% (moorland rivers)", central = "10.1% (weighted mean)",
                upper = "18.5% (agricultural rivers)")
factor_short <- c(lower = "4%", central = "10.1%", upper = "18.5%")

region_levels <- c("Overall", "Europe", "North America", "South America")

# --- data ----------------------------------------------------------------------
raw <- read.csv(in_file)
stopifnot(nrow(raw) == 3496, !anyDuplicated(raw$HYBAS_ID),
          !anyNA(raw[, c("median_DOC_TOC_bioav", "median_DIN", "median_SRP")]))

raw <- raw %>%
  mutate(d1 = substr(format(HYBAS_ID, scientific = FALSE, trim = TRUE), 1, 1),
         region = case_when(d1 == "2" ~ "Europe",
                            d1 %in% c("7", "8") ~ "North America",
                            d1 == "6" ~ "South America",
                            d1 == "1" ~ "Africa",
                            d1 == "3" ~ "Asia",
                            TRUE ~ NA_character_))
stopifnot(!anyNA(raw$region))
print(table(raw$region))

dat <- imap_dfr(factors, function(f, nm) {
  raw %>% rfr_normalize(f) %>% classify_depletion() %>%
    mutate(bound = nm, factor_percent = f)
}) %>%
  mutate(bound = factor(bound, levels = names(factors)),
         depletion = factor(depletion, levels = class_order))
stopifnot(!anyNA(dat$depletion))

# --- percentages per region x factor x class -----------------------------------
pct <- bind_rows(dat %>% mutate(region = "Overall"), dat) %>%
  count(region, bound, depletion, name = "n_class") %>%
  complete(region, bound, depletion, fill = list(n_class = 0L)) %>%
  group_by(region, bound) %>%
  mutate(n_region = sum(n_class), percent = 100 * n_class / n_region) %>%
  ungroup()

# --- check against r04 (if r04 has been run) ---------------------------------------
if (file.exists(r04_csv)) {
  r04_tab <- read.csv(r04_csv, check.names = FALSE)
  for (b in names(factors)) {
    col <- grep(paste0("^", factors[[b]], "%"), names(r04_tab), value = TRUE)
    mine <- pct %>% filter(region == "Overall", bound == b)
    ref <- r04_tab[match(as.character(mine$depletion), r04_tab$depletion), col]
    cat(sprintf("r04 CSV check %-7s (%s): max |diff| = %.6f\n", b, col,
                max(abs(round(mine$percent, 4) - ref))))
  }
}

# --- percentages per region and reactivity factor (numbers for caption/text) ------
pct_out <- pct %>%
  filter(region %in% c(region_levels, "Africa", "Asia")) %>%
  mutate(col = paste0("pct_", c(lower = "4", central = "10.08", upper = "18.5")[as.character(bound)])) %>%
  select(region, n_region, depletion, col, percent) %>%
  pivot_wider(names_from = col, values_from = percent)
derived <- pct_out %>%
  filter(depletion %in% c("rOC", "rP & rOC")) %>%
  group_by(region, n_region) %>%
  summarise(across(starts_with("pct_"), sum), .groups = "drop") %>%
  mutate(depletion = "rN excess (rOC + rP & rOC)")
csv_tab <- bind_rows(pct_out %>% mutate(depletion = as.character(depletion)), derived) %>%
  mutate(region = factor(region, levels = c(region_levels, "Africa", "Asia")),
         depletion = factor(depletion, levels = c(class_order, "rN excess (rOC + rP & rOC)"))) %>%
  arrange(region, depletion) %>%
  mutate(pct_min = pmin(pct_4, pct_10.08, pct_18.5), pct_max = pmax(pct_4, pct_10.08, pct_18.5),
         across(starts_with("pct_"), ~ round(.x, 2)))
write.csv(csv_tab, "../output_data/depletion_class_percent_by_region_rOC_bounds.csv",
          row.names = FALSE)

fmt_n <- function(n) format(n, big.mark = ",", trim = TRUE)

# ---------- ternary building blocks (style of r_02 Fig. 1a) --------------------
zone_lines <- list(
  geom_path(data = data.frame(x = c(0.2, 0.2), y = c(0.8, 0.0), z = c(0.0, 0.8)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.0, 0.8), y = c(0.8, 0.0), z = c(0.2, 0.2)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.8, 0.0), y = c(0.2, 0.2), z = c(0.0, 0.8)),
            aes(x, y, z), colour = "black", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE))
rfr_point <- geom_point(data = data.frame(x = 1/3, y = 1/3, z = 1/3), aes(x = x, y = y, z = z),
                        size = 1.8, colour = "black", inherit.aes = FALSE)
tern_theme <- function(base = 8) {
  list(Tlab("") , Llab(""), Rlab(""),
       # double braces: ggplot2 4 passes unknown ternary labels through cli (which
       # treats {x} as code); "{{" prints as "{" there and is plain grouping in TeX.
       Tarrowlab("rOC$_{{RFR}}$ (%)"), Larrowlab("rP$_{{RFR}}$ (%)"), Rarrowlab("rN$_{{RFR}}$ (%)"),
       theme_light(base_size = base), theme_showarrows(), theme_latex(TRUE),
       theme(tern.axis.text = element_text(colour = "black"),
             tern.axis.arrow.text = element_text(colour = "black", size = base + 1),
             tern.axis.text.L = element_text(angle = 60),
             tern.axis.text.R = element_text(angle = -60)))
}
# confidence envelope with a white halo underneath (keeps lines legible over points)
conf_env <- function(d, breaks, colour, linetype, lw = 0.45, halo = TRUE) {
  l <- list()
  if (halo) l <- c(l, list(geom_confidence_tern(data = d, aes(x = p_imbal, y = c_imbal, z = n_imbal),
                                                inherit.aes = FALSE, breaks = breaks,
                                                colour = "white", linewidth = lw + 0.9, linetype = "solid")))
  c(l, list(geom_confidence_tern(data = d, aes(x = p_imbal, y = c_imbal, z = n_imbal),
                                 inherit.aes = FALSE, breaks = breaks,
                                 colour = colour, linewidth = lw, linetype = linetype)))
}
# label positions for 50/90/95 % of the CENTRAL envelopes (as r_02, slightly moved)
conf_lab_central <- data.frame(x = c(0.33, 0.23, 0.25), y = c(0.17, 0.40, 0.50),
                               z = c(0.50, 0.33, 0.25), label = c("50%", "90%", "95%"))

col_c <- "#DAA520"; col_n <- "#006400"; col_p <- "#4169E1"   # rOC, rN, rP (as r07)
env_col <- c(lower = "#1f5fa8", central = "black", upper = "#a50f15")
env_lty <- c(lower = "22", central = "solid", upper = "longdash")

d_c <- dat %>% filter(bound == "central")
d_l <- dat %>% filter(bound == "lower")
d_u <- dat %>% filter(bound == "upper")

fs <- 11   # base font size (pt) at 18 cm figure width

# --- a: ternary ---------------------------------------------------------------
key_lab <- c("4%", "10.1% (weighted mean)", "18.5%")
leg_df  <- data.frame(x = 1/3, y = 1/3, z = 1/3, env = factor(key_lab, levels = key_lab))
set.seed(42)
p_a <- ggtern(d_c, aes(x = p_imbal, y = c_imbal, z = n_imbal)) +
  geom_point(aes(colour = depletion), alpha = 0.4, size = 1.1, stroke = 0,
             position = position_jitter_tern(x = 0.02, y = 0.02, z = 0.02), show.legend = FALSE) +
  scale_colour_manual(values = my_colors2) +
  zone_lines +
  conf_env(d_l, 0.95, env_col["lower"], env_lty["lower"], lw = 0.6) +
  conf_env(d_u, 0.95, env_col["upper"], env_lty["upper"], lw = 0.6) +
  conf_env(d_c, c(0.5, 0.9, 0.95), "black", "solid", lw = 0.6) +
  rfr_point +
  # coloured "95%" labels on the 4 % and 18.5 % envelopes
  geom_text(data = data.frame(x = c(0.155, 0.225), y = c(0.685, 0.315), z = c(0.16, 0.46),
                              label = "95%", col = c("upper", "lower")),
            aes(x = x, y = y, z = z, label = label), colour = env_col[c("upper", "lower")],
            fontface = "bold", inherit.aes = FALSE, size = 3.2, position = "identity") +
  geom_text(data = conf_lab_central, aes(x = x, y = y, z = z, label = label),
            inherit.aes = FALSE, size = 3.2, position = "identity") +
  geom_path(data = leg_df, aes(x = x, y = y, z = z, linetype = env), inherit.aes = FALSE, colour = NA) +
  scale_linetype_manual(name = "Reactive fraction of OC", values = setNames(unname(env_lty), key_lab)) +
  guides(linetype = guide_legend(override.aes = list(colour = unname(env_col), linewidth = 0.7),
                                 keywidth = unit(0.9, "cm"), title.position = "top", title.hjust = 0.5)) +
  tern_theme(fs) +
  theme(tern.axis.arrow = element_line(colour = NA),   # labels only, no arrow lines (as published)
        # element colours as in Figure 3 (r07): rOC goldenrod, rN dark green, rP blue
        tern.axis.line.T = element_line(colour = col_c, linewidth = 0.5),
        tern.axis.line.L = element_line(colour = col_p, linewidth = 0.5),
        tern.axis.line.R = element_line(colour = col_n, linewidth = 0.5),
        tern.axis.text.T = element_text(colour = col_c),
        tern.axis.text.L = element_text(colour = col_p, angle = 60),
        tern.axis.text.R = element_text(colour = col_n, angle = -60),
        tern.axis.arrow.text.T = element_text(colour = col_c, size = fs + 2),
        tern.axis.arrow.text.L = element_text(colour = col_p, size = fs + 2),
        tern.axis.arrow.text.R = element_text(colour = col_n, size = fs + 2, vjust = 0.15),
        legend.title = element_text(size = fs),
        legend.position = "bottom", legend.direction = "vertical",
        legend.text = element_text(size = fs), legend.key.height = unit(0.3, "cm"),
        legend.spacing.y = unit(0, "cm"),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(0.15, "cm"),
        plot.margin = margin(4, 0, 0, 0))

# --- b: map at 10.08 % only ---------------------------------------------------
cent  <- read.csv(cent_file)
map_d <- d_c %>% select(HYBAS_ID, depletion) %>% left_join(cent, by = "HYBAS_ID")
stopifnot(nrow(map_d) == 3496, !anyNA(map_d$centroid_lon))
world <- map_data("world")
deg <- function(x, pos, neg) paste0(abs(x), "°", ifelse(x < 0, neg, ifelse(x > 0, pos, "")))
p_b <- ggplot() +
  geom_polygon(data = world, aes(long, lat, group = group), fill = "grey88", colour = "grey75",
               linewidth = 0.1) +
  geom_point(data = map_d, aes(centroid_lon, centroid_lat, colour = depletion),
             alpha = 0.5, size = 1, stroke = 0, show.legend = FALSE) +
  scale_colour_manual(values = my_colors2) +
  coord_quickmap(xlim = c(-170, 180), ylim = c(-58, 84), expand = FALSE) +
  scale_x_continuous(breaks = seq(-120, 120, 60), labels = function(x) deg(x, "E", "W")) +
  scale_y_continuous(breaks = c(-50, 0, 50), labels = function(x) deg(x, "N", "S")) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = fs) +
  theme(axis.text = element_text(colour = "black", size = fs - 1), panel.grid = element_line(linewidth = 0.2))

# --- c: bars, 2 x 2 in the published order --------------------------------------
pct <- pct %>% mutate(region = ifelse(region == "Overall", "All catchments", region))   # rev1: "Global" -> "All catchments" (reviewer 1)
reg_order <- c("North America", "Europe", "South America", "All catchments")
n_reg <- pct %>% distinct(region, n_region)
bw <- pct %>% filter(region %in% reg_order) %>%
  select(region, depletion, bound, percent) %>%
  pivot_wider(names_from = bound, values_from = percent) %>%
  left_join(n_reg, by = "region") %>%
  mutate(pmin = pmin(lower, central, upper), pmax = pmax(lower, central, upper),
         panel = factor(paste0(region, " n = ", fmt_n(n_region)),
                        levels = sapply(reg_order, function(r)
                          paste0(r, " n = ", fmt_n(n_reg$n_region[n_reg$region == r])))))
ends <- bw %>% select(panel, depletion, lower, upper) %>%
  pivot_longer(c(lower, upper), names_to = "bound", values_to = "percent") %>%
  mutate(bound = factor(c(lower = "4%", upper = "18.5%")[bound], levels = c("4%", "18.5%")))
p_c <- ggplot(bw, aes(x = depletion)) +
  geom_col(aes(y = central, fill = depletion), colour = "black", linewidth = 0.25, width = 0.85) +
  geom_errorbar(aes(ymin = pmin, ymax = pmax), width = 0, linewidth = 0.4) +
  geom_point(data = ends, aes(y = percent, shape = bound), size = 1.6, stroke = 0.5,
             colour = "black", fill = "white") +
  facet_wrap(~ panel, ncol = 2) +
  scale_fill_manual(values = my_colors2, breaks = class_order, name = "Depletion in") +
  scale_shape_manual(values = c("4%" = 21, "18.5%" = 19),
                     name = "Reactive fraction of OC (bars: 10.1%):") +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), expand = expansion(mult = c(0, 0.02))) +
  ylab("Percent of catchments") +
  guides(fill = guide_legend(nrow = 1, order = 1, title.position = "top", title.hjust = 0.5),
         shape = guide_legend(order = 2, override.aes = list(size = 2.2))) +
  theme_classic(base_size = fs) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), axis.title.x = element_blank(),
        axis.text.y = element_text(colour = "black"),
        strip.background = element_blank(), strip.text = element_text(size = fs + 1, hjust = 0),
        legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0.1, "cm"),
        legend.title = element_text(size = fs + 3), legend.text = element_text(size = fs + 1),
        legend.key.size = unit(0.55, "cm"), panel.spacing = unit(0.6, "cm"))

# --- compose (like the published figure) -----------------------------------------
g_a <- ggtern::ggplotGrob(p_a)
top <- plot_grid(g_a, p_b, ncol = 2, rel_widths = c(0.46, 0.54), labels = c("a", "b"),
                 label_size = fs + 6)
bottom <- plot_grid(p_c + theme(plot.margin = margin(18, 5, 5, 5)), labels = "c",
                    label_size = fs + 6, label_x = 0.0)
fig <- plot_grid(top, bottom, ncol = 1, rel_heights = c(0.49, 0.51))
for (ext in c("png", "pdf"))
  ggplot2::ggsave(file.path(out_dir, paste0("figure1_ternary_map_barplots.", ext)), fig, width = 18, height = 20,
                  units = "cm", dpi = 300, bg = "white")
cat("written", file.path(out_dir, "figure1_ternary_map_barplots.png/.pdf"), "\n")
