
## LIC-package BCR figure

library(dplyr)
library(tidyr)
library(ggplot2)

results_dir <- if (dir.exists("../results")) "../results" else "results"
if (!exists("lic_pkg")) {
  stop("Object 'lic_pkg' not found — run structural_scenarios_CO.R (section 6), ",
       "which builds the LIC package table in memory and sources this script.")
}

# Style
base_font <- "Helvetica"
col_cost  <- "#7a5a2a"
cat_cols  <- c("Occupational productivity" = "#2a78d6",
               "Employment"                = "#1baf7a",
               "Caregiver productivity"    = "#4a3aa7",
               "Learning"                  = "#e87ba4")
lab_cols  <- c("Occupational productivity" = "white",
               "Employment"                = "#0b0b0b",
               "Caregiver productivity"    = "white",
               "Learning"                  = "#0b0b0b")

pkg_levels <- c("Interventions 1-2\n(base case)",
                "Interventions 1-4\n(+ refraction & surgical capacity)",
                "All six\ninterventions")

fig_dat <- lic_pkg %>%
  mutate(pkg = factor(pkg_levels[match(package, c("int_1_2", "int_1_4", "all_six"))],
                      levels = pkg_levels)) %>%
  pivot_longer(c(occ_productivity_m, employment_m, caregiver_m, learning_m),
               names_to = "category", values_to = "usd_m") %>%
  mutate(category = recode(category,
                           occ_productivity_m = "Occupational productivity",
                           employment_m       = "Employment",
                           caregiver_m        = "Caregiver productivity",
                           learning_m         = "Learning"),
         # first level plots on top of the stack; order = top-to-bottom
         category = factor(category, levels = c("Learning",
                                                "Caregiver productivity",
                                                "Employment",
                                                "Occupational productivity")))

totals <- lic_pkg %>%
  mutate(pkg = factor(pkg_levels[match(package, c("int_1_2", "int_1_4", "all_six"))],
                      levels = pkg_levels))

# label only segments large enough to carry text
lab_min <- 0.05 * max(totals$benefits_m)
lab_dat <- fig_dat %>%
  group_by(pkg) %>%
  arrange(desc(category), .by_group = TRUE) %>%   # factor levels are top-first
  mutate(ypos = cumsum(usd_m) - usd_m / 2) %>%
  ungroup() %>%
  filter(usd_m >= lab_min)

fig <- ggplot(fig_dat, aes(pkg, usd_m, fill = category)) +
  geom_col(width = 0.56, colour = "#fcfcfb", linewidth = 0.5) +
  geom_text(data = lab_dat, inherit.aes = FALSE,
            aes(pkg, ypos, label = sprintf("%.0f", usd_m), colour = category),
            size = 3.0, family = base_font, show.legend = FALSE) +
  # delivery cost marker + label
  geom_segment(data = totals, inherit.aes = FALSE,
               aes(x = as.numeric(pkg) - 0.28, xend = as.numeric(pkg) + 0.28,
                   y = cost_m, yend = cost_m),
               colour = col_cost, linewidth = 1) +
  # two-line label so it fits the gap between bars without overlapping the
  # neighbouring bar
  geom_text(data = totals, inherit.aes = FALSE,
            aes(x = as.numeric(pkg) + 0.32, y = cost_m,
                label = sprintf("Cost\nUS$%.0fm", cost_m)),
            hjust = 0, lineheight = 0.95, size = 2.9,
            colour = col_cost, family = base_font) +
  # within-LIC BCR above each bar
  geom_text(data = totals, inherit.aes = FALSE,
            aes(pkg, benefits_m,
                label = sprintf("LIC BCR = %.1f", LIC_BCR)),
            vjust = -0.7, size = 3.4, fontface = "bold",
            colour = "grey15", family = base_font) +
  scale_fill_manual(values = cat_cols, name = NULL) +
  scale_colour_manual(values = lab_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  scale_x_discrete(expand = expansion(add = c(0.55, 0.85))) +
  labs(title = "Low-income countries: monetised benefits, costs and benefit-cost ratio by intervention package",
       subtitle = "US$ millions, 2026-2030, across the 20 low-income countries; segment labels are category benefits",
       x = NULL, y = "US$ millions") +
  theme_minimal(base_size = 11, base_family = base_font) +
  theme(
    plot.title         = element_text(face = "bold", size = 11, margin = margin(b = 2)),
    plot.subtitle      = element_text(size = 8.8, colour = "grey35", margin = margin(b = 10)),
    axis.title.y       = element_text(size = 9, colour = "grey25", margin = margin(r = 6)),
    axis.text.x        = element_text(size = 8.8, colour = "grey10", lineheight = 1.05),
    axis.text.y        = element_text(size = 8.5, colour = "grey35"),
    legend.position    = "right",
    legend.text        = element_text(size = 8.5),
    legend.key.size    = unit(0.9, "lines"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
    plot.margin        = margin(8, 12, 8, 8)
  )

pdf_path <- file.path(results_dir, "Figure_LIC_package_BCR.pdf")
png_path <- file.path(results_dir, "Figure_LIC_package_BCR.png")
svg_path <- file.path(results_dir, "Figure_LIC_package_BCR.svg")

ggsave(pdf_path, fig, width = 8, height = 5, device = pdf)
ggsave(png_path, fig, width = 8, height = 5, dpi = 300, device = ragg::agg_png)
ggsave(svg_path, fig, width = 8, height = 5, device = svglite::svglite)

