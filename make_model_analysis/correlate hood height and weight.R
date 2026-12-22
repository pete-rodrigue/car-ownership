library(dplyr); library(readxl); library(stringr)
library(ggplot2); library(ggrepel)

norm <- function(x) str_to_upper(str_remove_all(str_squish(x), "-"))

setwd("~/GitHub/car-ownership/make_model_analysis")

hood <- read_excel("hood_heights.xlsx", sheet = "Hood_heights") |>
  select(nameplate = 2, hood_body = 3, hood_in = 4) |>
  filter(!is.na(hood_in)) |> mutate(nameplate = norm(nameplate))

wt <- read_excel("dc_vehicle_weights_epa.xlsx", sheet = "Recommended_Weights") |>
  transmute(nameplate = norm(`Nameplate (harmonized)`),
            weight_lb = as.numeric(`EPA curb (lb)`)) |>
  summarise(weight_lb = median(weight_lb, na.rm = TRUE), .by = nameplate)

# ---- Battery-electric nameplates (DMV: BEV passenger vehicles < 5,000 lb subtract 1,000 lb) ----
# Matches normalized names (uppercase, hyphens removed: MACH-E -> MACHE, F-150 -> F150).
ev_pattern <- regex(paste0(
  "^(TESLA|RIVIAN|LUCID|POLESTAR) ",
  "|\\b(BOLT|EQUINOX EV|BLAZER EV|SILVERADO EV|HUMMER EV|MACHE|LIGHTNING|IONIQ ?[56]|",
  "KONA ELECTRIC|EV[3-9]|NIRO EV|ID\\.?4|LEAF|ARIYA|LYRIQ|PROLOGUE|BZ4X|SOLTERRA|",
  "TAYCAN|IPACE|ETRON|EQ[ABES]|I4|I5|I7|IX|EX30|C40|XC40 RECHARGE|GV60)\\b"))
ev_add  <- character(0)   # nameplates to force in, e.g. "MINI COOPER SE"
ev_drop <- character(0)   # false positives to remove

d <- inner_join(hood, wt, by = "nameplate") |>
  filter(!is.na(weight_lb), !is.na(hood_in)) |>
  mutate(is_ev       = (str_detect(nameplate, ev_pattern) | nameplate %in% ev_add) &
           !nameplate %in% ev_drop,
         ev_discount = is_ev & weight_lb < 5000,
         fee_weight  = if_else(ev_discount, weight_lb - 1000, weight_lb))

# Check which nameplates were flagged as EVs
d |> filter(is_ev) |> select(nameplate, weight_lb, fee_weight, ev_discount) |> arrange(weight_lb) |> print(n = Inf)

nrow(d)
# Correlations: actual weight vs. the weight DC charges on
tibble(weight = c("Actual (EPA curb)", "DC fee weight"),
       pearson  = c(cor(d$hood_in, d$weight_lb), cor(d$hood_in, d$fee_weight)),
       spearman = c(cor(d$hood_in, d$weight_lb, method = "spearman"),
                    cor(d$hood_in, d$fee_weight, method = "spearman")),
       r2       = c(summary(lm(hood_in ~ weight_lb, d))$r.squared,
                    summary(lm(hood_in ~ fee_weight, d))$r.squared))
d |> summarise(r = cor(hood_in, fee_weight), n = n(), .by = hood_body)   # within body type

# How well DC's brackets (on fee weight) sort hood height
d |> mutate(bracket = cut(fee_weight, c(0, 3500, 5000, 6000, Inf), right = FALSE,
                          labels = c("<3.5k $70", "3.5-5k $175", "5-6k $300", "6k+ $550"))) |>
  summarise(n = n(), n_ev = sum(is_ev), p10 = quantile(hood_in, .1), median = median(hood_in),
            p90 = quantile(hood_in, .9), share_over_40 = mean(hood_in > 40), .by = bracket) |>
  arrange(bracket)

# ---- Plot ----
r_p <- cor(d$hood_in, d$fee_weight)
r_s <- cor(d$hood_in, d$fee_weight, method = "spearman")

fit <- lm(hood_in ~ fee_weight, d)
d <- d |> mutate(resid = resid(fit),
                 label = if_else(rank(-abs(resid)) <= 12, str_to_title(nameplate), NA_character_))

xr <- range(c(d$weight_lb, d$fee_weight))
brackets <- tibble(xmin = c(0, 3500, 5000, 6000), xmax = c(3500, 5000, 6000, Inf),
                   fee  = c("$70", "$175", "$300", "$550+")) |>
  filter(xmin < xr[2])

ggplot(d, aes(fee_weight, hood_in)) +
  geom_rect(data = brackets, inherit.aes = FALSE,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = rep(c("grey96", "grey90"), length.out = nrow(brackets))) +
  geom_text(data = brackets, inherit.aes = FALSE,
            aes(x = (pmax(xmin, xr[1]) + pmin(xmax, xr[2])) / 2,
                y = max(d$hood_in) + 1.5, label = paste("DC fee", fee)),
            size = 3, colour = "grey40") +
  geom_hline(yintercept = 40, linetype = "dashed", colour = "grey40") +
  annotate("text", x = xr[1], y = 40.4, hjust = 0, size = 3, colour = "grey40",
           label = "IIHS: hoods > 40 in. ~45% more likely to kill a pedestrian") +
  geom_segment(data = filter(d, ev_discount),
               aes(x = weight_lb, xend = fee_weight + 60, y = hood_in, yend = hood_in),
               colour = "grey55", linewidth = 0.3,
               arrow = arrow(length = unit(0.08, "inches"), type = "closed")) +
  geom_smooth(method = "lm", se = TRUE, colour = "black", linewidth = 0.6) +
  geom_point(aes(colour = hood_body, shape = is_ev), size = 2.2, alpha = 0.85) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17),
                     labels = c("Gas/hybrid", "Battery-electric"), name = NULL) +
  geom_text_repel(aes(label = label), size = 2.8, max.overlaps = Inf, na.rm = TRUE,
                  min.segment.length = 0, colour = "grey20") +
  scale_x_continuous(labels = scales::comma, limits = c(xr[1] - 100, NA),
                     expand = expansion(mult = 0.02)) +
  labs(title = "Vehicle weight is a loose proxy for hood height",
       subtitle = sprintf("Pearson r = %.2f, Spearman ρ = %.2f, n = %d nameplates (weight as DC charges it)",
                          r_p, r_s, nrow(d)),
       x = "Weight DC uses for the registration fee (lb)",
       y = "Hood leading-edge height (in.)", colour = "Body type",
       caption = paste("Arrows: battery-electric vehicles under 5,000 lb, which DC charges as 1,000 lb lighter.",
                       "Hood heights: carsized.com photo measurements. Weights: EPA curb weight.",
                       "Shading: DC passenger registration fee brackets (Mar 2026).", sep = "\n")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title.position = "plot")

# ggsave("hood_vs_weight.png", width = 9, height = 6.5, dpi = 300, bg = "white")