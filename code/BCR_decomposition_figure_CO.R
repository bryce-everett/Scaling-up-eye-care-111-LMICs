
## BCR decomposition figure — waterfall

# Source model and add missing package
source("IC_Model_final_CO.R", echo = FALSE)
library("patchwork")


# Style
col_benefit <- "#5a9a6d"; col_benefit_dk <- "#2f5d3a"
col_cost    <- "#caa84a"; col_cost_dk    <- "#7a5a2a"
base_font   <- "Helvetica"
bcr_total   <- ben_total / cost_total          # overall BCR (= 28.2)

theme_decomp <- theme_minimal(base_size = 11, base_family = base_font) +
  theme(
    plot.title      = element_text(face = "bold", size = 11.5, margin = margin(b = 2)),
    plot.subtitle   = element_text(size = 9,  colour = "grey35", margin = margin(b = 8)),
    axis.title.y    = element_text(size = 9,  colour = "grey25", margin = margin(r = 6)),
    axis.text.x     = element_text(size = 8,  colour = "grey10", lineheight = 0.95),
    axis.text.y     = element_text(size = 8.5, colour = "grey35"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
    plot.margin     = margin(8, 10, 8, 8)
  )

# Waterfall coordinates: running bars for each component, then a full-height total bar
bar_hw <- 0.33
waterfall_frame <- function(df, total_name, total_value) {
  df %>%
    mutate(start = lag(cumsum(value), default = 0),
           end   = cumsum(value),
           is_total = FALSE) %>%
    bind_rows(tibble(name = total_name, value = total_value,
                     start = 0, end = total_value, is_total = TRUE)) %>%
    mutate(idx = row_number())
}

# Panel a: contribution to the BCR by benefit category (waterfall to the overall BCR)
panelA <- table1A %>%
  filter(Category != "Total") %>%
  mutate(
    value  = Estimate_USD / cost_total,              # additive contribution to BCR
    usd_bn = Estimate_USD / 1e9,
    name   = recode(Category, "Caregiving" = "Caregiver productivity")
  ) %>%
  arrange(desc(value)) %>%
  select(name, value, usd_bn)

wfA <- waterfall_frame(panelA, "Overall BCR", bcr_total) %>%
  mutate(
    usd_bn = ifelse(is_total, ben_total / 1e9, usd_bn),
    lab    = ifelse(is_total,
                    sprintf("%.1f\n(US$%.1fB)", value, usd_bn),
                    sprintf("+%.1f\n(US$%.1fB)", value, usd_bn)),
    fill   = ifelse(is_total, col_benefit_dk, col_benefit)
  )

pA <- ggplot(wfA) +
  geom_rect(aes(xmin = idx - bar_hw, xmax = idx + bar_hw,
                ymin = start, ymax = end, fill = fill)) +
  geom_segment(data = head(wfA, -1),
               aes(x = idx + bar_hw, xend = idx + 1 - bar_hw, y = end, yend = end),
               linetype = "22", colour = "grey55", linewidth = 0.35) +
  geom_text(aes(x = idx, y = end, label = lab),
            vjust = -0.25, size = 2.95, colour = col_benefit_dk,
            family = base_font, lineheight = 0.95) +
  scale_fill_identity() +
  scale_x_continuous(breaks = wfA$idx, labels = str_wrap(wfA$name, width = 14),
                     expand = expansion(add = 0.55)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  coord_cartesian(clip = "off") +
  labs(title = "Contribution to the benefit-cost ratio, by benefit category",
       subtitle = sprintf("Overall BCR = %.1f  (US$%.1fB benefits / US$%.1fB cost)",
                          bcr_total, ben_total / 1e9, cost_total / 1e9),
       x = NULL, y = "Contribution to BCR (cumulative)") +
  theme_decomp

# Panel b: cost composition by intervention (waterfall to total cost)
panelB <- table1B %>%
  filter(Intervention != "Total") %>%
  mutate(
    value = Estimate_USD / 1e9,
    share = 100 * Estimate_USD / cost_total,
    name  = Intervention
  ) %>%
  arrange(desc(value)) %>%
  select(name, value, share)

wfB <- waterfall_frame(panelB, "Total cost", cost_total / 1e9) %>%
  mutate(
    share = ifelse(is_total, 100, share),
    lab   = ifelse(is_total,
                   sprintf("US$%.2fB\n(100%%)", value),
                   sprintf("+US$%.2fB\n(%.0f%%)", value, share)),
    fill  = ifelse(is_total, col_cost_dk, col_cost)
  )

pB <- ggplot(wfB) +
  geom_rect(aes(xmin = idx - bar_hw, xmax = idx + bar_hw,
                ymin = start, ymax = end, fill = fill)) +
  geom_segment(data = head(wfB, -1),
               aes(x = idx + bar_hw, xend = idx + 1 - bar_hw, y = end, yend = end),
               linetype = "22", colour = "grey55", linewidth = 0.35) +
  geom_text(aes(x = idx, y = end, label = lab),
            vjust = -0.25, size = 2.75, colour = col_cost_dk,
            family = base_font, lineheight = 0.95) +
  scale_fill_identity() +
  scale_x_continuous(breaks = wfB$idx, labels = str_wrap(wfB$name, width = 16),
                     expand = expansion(add = 0.55)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  coord_cartesian(clip = "off") +
  labs(title = "Cost composition, by intervention",
       subtitle = sprintf("Total cost = US$%.1fB over 2026-2030", cost_total / 1e9),
       x = NULL, y = "Cost (US$ billions, cumulative)") +
  theme_decomp

# Assemble & export
fig <- pA / pB +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(
    tag_levels = "a",
    theme = theme(plot.margin = margin(6, 6, 6, 6))
  ) &
  theme(plot.tag = element_text(face = "bold", size = 13, family = base_font))

out_dir <- if (exists("results_dir")) results_dir else "."
pdf_path <- file.path(out_dir, "Figure_BCR_decomposition.pdf")
png_path <- file.path(out_dir, "Figure_BCR_decomposition.png")
svg_path <- file.path(out_dir, "Figure_BCR_decomposition.svg")

ggsave(pdf_path, fig, width = 8.5, height = 9, device = pdf)
ggsave(png_path, fig, width = 8.5, height = 9, dpi = 300, device = ragg::agg_png)
ggsave(svg_path, fig, width = 8.5, height = 9, device = svglite::svglite)
