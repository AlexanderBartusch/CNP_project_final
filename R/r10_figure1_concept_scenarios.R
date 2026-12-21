############################################################################
# r10_figure1_concept_scenarios.R
# Revision 1, Science Advances aeh5021 (response to Reviewer 2, L60)
#
# Description:
#   Conceptual Figure 1 of the revised manuscript: hypothesized effects of
#   catchment drivers on the absolute concentrations of reactive organic carbon
#   (rOC), nitrogen (rN) and phosphorus (rP) and on their Redfield-normalized
#   shares (RFR; molar C:N:P = 106:16:1).
#   Every scenario starts at the Redfield ratio (all three shares 33 %, centre of
#   the ternary plot). The concentration changes are illustrative values based
#   on the literature cited in the caption of Figure 1.
#   Ternary layout and colours as in Figures 2 and 4 (r06, r07; ggtern:
#   x = rP left, y = rOC top, z = rN right).
#
# Try your own scenarios:
#   Edit the table `sc` below: rOC, rN and rP are the concentrations after the
#   change relative to before (1 = no change, 2 = +100 %, 0.5 = -50 %).
#   The script prints the resulting shares and draws one column per scenario
#   (change `ncol` and the figure width at the end for more or fewer columns).
#
# INPUT:  none (no data needed)
# OUTPUT: ../figures/figure1_concept_scenarios.png / .pdf
# Run:    cd R && Rscript r10_figure1_concept_scenarios.R
############################################################################

suppressPackageStartupMessages({ library(tidyverse); library(ggtern); library(cowplot) })
if (!interactive()) pdf(NULL)   # no Rplots.pdf

cols <- c(rOC = "#DAA520", rN = "#006400", rP = "#4169E1")   # as Figures 2 and 4 (r06, r07)
dark <- c(rOC = "#9C7A12", rN = "#006400", rP = "#4169E1")   # text colour (darker goldenrod)

# illustrative relative changes (after / before) per scenario -- **edit here for own scenarios**
sc <- tribble(
  ~panel, ~title,                           ~driver,                                   ~rOC, ~rN, ~rP,
  "A",    "Proportional change",       "Hypothetical: equal dilution\nof all three",          0.5,  0.5, 0.5,
  "B",    "Relative rN enrichment",    "Agriculture adds much rN\nand some rP",               1.0,  4.0, 1.5,
  "C",    "Relative rOC enrichment",   "Wetlands add rOC\nand retain rN",                     3.0,  0.5, 1.0,
  "D",    "Relative rP enrichment",    "Wastewater adds much rP,\nsome rN and rOC",           1.2,  1.2, 3.0)

# Redfield-normalized shares after the change (before: 1/3 each)
shares <- sc %>% mutate(s = rOC + rN + rP, c_after = rOC / s, n_after = rN / s, p_after = rP / s)
print(shares %>% select(panel, c_after, n_after, p_after) %>% mutate(across(-panel, ~ round(100 * .x, 1))))

fs <- 7
# bar panels: change after vs. before in % (bars start at 0 = no change), same style and same y axis
#   for both rows as Figure 5 (r11); type "conc": absolute concentrations; type "rfr": Redfield-normalized shares
bar_panel <- function(i, type = c("conc", "rfr")) {
  type <- match.arg(type)
  r <- shares[i, ]
  v <- if (type == "conc") 100 * c(r$rOC, r$rN, r$rP) - 100 else 300 * c(r$c_after, r$n_after, r$p_after) - 100
  d <- tibble(element = factor(c("rOC", "rN", "rP"), levels = c("rOC", "rN", "rP")), value = v,
              txt = ifelse(abs(v) < 0.5, "±0", sprintf("%+d", round(v))),
              vj = ifelse(v >= 0, -0.4, 1.4))
  xlab <- if (type == "conc") c("rOC", "rN", "rP") else
    c(expression(rOC[RFR]), expression(rN[RFR]), expression(rP[RFR]))
  ylab <- if (type == "conc") "Concentration\nchange (%)" else "Redfield-normalized\nshare change (%)"
  p <- ggplot(d, aes(element, value, fill = element)) +
    geom_hline(yintercept = 0, colour = "black", linewidth = 0.3) +
    geom_col(width = 0.6) +
    geom_text(aes(label = txt, colour = element, vjust = vj), size = 2.8, fontface = "bold") +
    scale_fill_manual(values = cols, guide = "none") +
    scale_colour_manual(values = dark, guide = "none") +
    scale_x_discrete(labels = xlab) +
    scale_y_continuous(limits = c(-135, 375), breaks = seq(-100, 300, 100), expand = c(0, 0)) +
    labs(x = NULL, y = if (i == 1) ylab else NULL) +
    theme_classic(base_size = fs) +
    theme(axis.text.x = element_text(colour = dark, size = fs + 2), axis.line.x = element_blank(),
          axis.ticks.length.x = unit(4, "pt"), axis.ticks.x = element_line(linewidth = 0.4),
          plot.title = element_text(face = "bold", size = fs + 0.5),
          plot.subtitle = element_text(colour = "grey30", size = fs),
          plot.margin = margin(4, 6, 2, 4))
  if (i != 1) p <- p + theme(axis.text.y = element_blank())   # same scale: y numbers only in column A
  if (type == "conc") p <- p + labs(title = paste0(r$panel, "   ", r$title), subtitle = r$driver)
  p
}

zone_lines <- list(   # depletion zones (20 % lines) as in Figure 1
  geom_path(data = data.frame(x = c(0.2, 0.2), y = c(0.8, 0.0), z = c(0.0, 0.8)), aes(x, y, z),
            colour = "grey50", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.0, 0.8), y = c(0.8, 0.0), z = c(0.2, 0.2)), aes(x, y, z),
            colour = "grey50", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE),
  geom_path(data = data.frame(x = c(0.8, 0.0), y = c(0.2, 0.2), z = c(0.0, 0.8)), aes(x, y, z),
            colour = "grey50", linetype = "dashed", linewidth = 0.3, inherit.aes = FALSE))

tern_panel <- function(i) {
  r <- shares[i, ]
  before <- data.frame(x = 1/3, y = 1/3, z = 1/3)
  after  <- data.frame(x = r$p_after, y = r$c_after, z = r$n_after)
  p <- ggtern(before, aes(x, y, z)) + zone_lines
  tip <- before + 0.88 * (after - before)
  if (r$panel != "A")
    p <- p + geom_path(data = rbind(before, tip), aes(x, y, z),
                       arrow = arrow(length = unit(0.18, "cm"), type = "closed"),
                       linewidth = 0.7, inherit.aes = FALSE)
  p <- p + geom_point(data = before, shape = 21, fill = "white", size = 1.8, stroke = 0.7) +
    (if (r$panel != "A") geom_point(data = after, size = 1.8) else NULL) +
    Tlab("") + Llab("") + Rlab("") +
    Tarrowlab("rOC$_{{RFR}}$ (%)") + Larrowlab("rP$_{{RFR}}$ (%)") + Rarrowlab("rN$_{{RFR}}$ (%)") +
    theme_light(base_size = fs) + theme_showarrows() + theme_latex(TRUE) +
    theme(tern.axis.line.T = element_line(colour = cols["rOC"], linewidth = 0.5),
          tern.axis.line.L = element_line(colour = cols["rP"], linewidth = 0.5),
          tern.axis.line.R = element_line(colour = cols["rN"], linewidth = 0.5),
          tern.axis.text.T = element_text(colour = dark["rOC"]),
          tern.axis.text.L = element_text(colour = dark["rP"], angle = 60),
          tern.axis.text.R = element_text(colour = dark["rN"], angle = -60),
          tern.axis.arrow.T = element_line(colour = dark["rOC"], linewidth = 0.8),
          tern.axis.arrow.L = element_line(colour = dark["rP"], linewidth = 0.8),
          tern.axis.arrow.R = element_line(colour = dark["rN"], linewidth = 0.8),
          tern.axis.arrow.text.T = element_text(colour = dark["rOC"], size = fs + 1, vjust = -0.1),
          tern.axis.arrow.text.L = element_text(colour = dark["rP"], size = fs + 1, vjust = -0.1),
          tern.axis.arrow.text.R = element_text(colour = dark["rN"], size = fs + 1, vjust = 0.75),
          plot.margin = margin(-32, 0, 2, 0), tern.axis.arrow.sep = 0.08, tern.panel.expand = 0.26,
          plot.background = element_rect(fill = NA, colour = NA))
  g <- ggtern::ggplotGrob(p); g$layout$clip <- "off"   # keep the rN axis label from being clipped
  # molar C:N:P ratio after the change (before: Redfield, 106:16:1), normalized to P = 1
  f <- function(x) format(round(x))
  ratio <- sprintf("%s:%s:1", f(106 * r$rOC / r$rP), f(16 * r$rN / r$rP))
  txt <- if (r$panel == "A") "C:N:P stays at 106:16:1" else paste("C:N:P 106:16:1 →", ratio)
  ggdraw(clip = "off") + draw_grob(g) + draw_label(txt, size = fs, y = 0.12)   # directly below the rN axis title
}

out_dir <- "../figures"; dir.create(out_dir, showWarnings = FALSE)
# column A carries the y-axis titles; widen it by `ylab_w` and shift its ternary plot right by the same
# amount, so that all ternary plots sit centred under their bar plots
ylab_w <- 0.13
cols_fig <- lapply(seq_len(nrow(sc)), function(i) {
  tp <- if (i == 1) plot_grid(NULL, tern_panel(i), nrow = 1, rel_widths = c(ylab_w, 1)) else tern_panel(i)
  plot_grid(bar_panel(i, "conc"), tp, bar_panel(i, "rfr"), ncol = 1, rel_heights = c(0.345, 0.355, 0.26))
})
fig <- plot_grid(plotlist = cols_fig, ncol = nrow(sc), rel_widths = c(1 + ylab_w, 1, 1, 1))
for (ext in c("png", "pdf"))
  ggplot2::ggsave(file.path(out_dir, paste0("figure1_concept_scenarios.", ext)), fig, width = 18, height = 10.75, units = "cm",
                  dpi = 300, bg = "white", device = if (ext == "pdf") cairo_pdf else "png")
cat("written", file.path(out_dir, "figure1_concept_scenarios.png/.pdf"), "\n")
