library(ggplot2); library(scales)
library(sf); library(dplyr); library(tidycensus)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

road <- st_read("/vsizip/Roadway_Block.zip/Roadway_Block.shp", quiet = TRUE) |>
  st_zm() |> st_transform(26985)                       # drop Z; DC State Plane (m)

rpp  <- st_read("/vsizip/Residential_Parking_Permit_Blocks.zip/Residential_Parking_Permit_Blocks.shp",
                quiet = TRUE) |> st_drop_geometry()

bg <- get_acs(geography = "block group", variables = c(mhhi = "B19013_001"),
              state = "DC", year = 2024, survey = "acs5", geometry = TRUE) |>
  st_transform(26985) |>
  select(GEOID, mhhi = estimate, mhhi_moe = moe)

# RPP flag: match on BLOCKKEY, fall back to MAR_ID (keys changed between layer vintages)
road <- road |>
  mutate(rpp = BLOCKKEY %in% rpp$BLOCKKEY |
           (!is.na(MAR_ID) & MAR_ID %in% na.omit(rpp$MAR_ID)))

# Area-weight BG medians using a 20 m flat-ended buffer around each centerline
w <- road |>
  select(BLOCKKEY) |>
  st_buffer(20, endCapStyle = "FLAT") |>
  st_intersection(bg) |>
  mutate(a = as.numeric(st_area(geometry))) |>
  st_drop_geometry() |>
  group_by(BLOCKKEY) |>
  summarise(
    bg_mhhi          = if (any(!is.na(mhhi))) weighted.mean(mhhi[!is.na(mhhi)], a[!is.na(mhhi)]) else NA_real_,
    share_w_data     = sum(a[!is.na(mhhi)]) / sum(a),
    n_bg             = n_distinct(GEOID),
    .groups = "drop"
  )

blocks <- road |>
  st_drop_geometry() |>
  select(BLOCKKEY, BLOCK_NAME, WARD_ID, ANC_ID, rpp) |>
  left_join(w, by = "BLOCKKEY")

blocks |> group_by(rpp) |> summarise(n = n(), median_of_bg_mhhi = median(bg_mhhi, na.rm = TRUE))


# Rebuild `blocks` with street length and a few extra fields
blocks <- road |>
  mutate(len_m = as.numeric(st_length(geometry))) |>
  st_drop_geometry() |>
  select(BLOCKKEY, BLOCK_NAME, WARD_ID, ANC_ID, FHWAFUNCTI, len_m, rpp) |>
  left_join(w, by = "BLOCKKEY") |>
  mutate(rpp_lab = factor(if_else(rpp, "RPP block", "Non-RPP block"),
                          levels = c("RPP block", "Non-RPP block")),
         ward = paste("Ward", WARD_ID))

local_only <- FALSE   # TRUE = compare only local streets (FHWA class 7), a closer apples-to-apples
d <- blocks |> filter(!is.na(bg_mhhi), WARD_ID != "", !local_only | FHWAFUNCTI == 7)

wmed <- function(x, w) { o <- order(x); x[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }
pal  <- c("RPP block" = "#257de0", "Non-RPP block" = "#8a8a8a")
cap  <- "Block-group median HH income from ACS 2020–24 (top-coded at $250k), area-weighted to a 20 m buffer around each block.\nWeighted by street length."

# 1. Distribution of income, RPP vs. non-RPP ------------------------------------------
meds <- d |> group_by(rpp_lab) |> summarise(med = wmed(bg_mhhi, len_m), .groups = "drop")

p1 <- d |>
  group_by(rpp_lab) |> mutate(wt = len_m / sum(len_m)) |> ungroup() |>
  ggplot(aes(bg_mhhi, weight = wt, color = rpp_lab, fill = rpp_lab)) +
  geom_density(alpha = 0.12, linewidth = 0.8, adjust = 0.8) +
  geom_vline(data = meds, aes(xintercept = med, color = rpp_lab), linetype = "dashed", linewidth = 0.6) +
  geom_text(data = meds, aes(x = med, y = Inf, label = paste0("Median ", dollar(med, scale = 1e-3, suffix = "k")),
                             color = rpp_lab), vjust = 1.5, hjust = -0.05, size = 3.5, inherit.aes = FALSE) +
  scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "k"), breaks = seq(0, 250e3, 50e3)) +
  scale_color_manual(values = pal) + scale_fill_manual(values = pal) +
  labs(title = "Median household income of the surrounding block groups, RPP vs. non-RPP blocks",
       x = "Block-group median household income", y = "Share of street length", color = NULL, fill = NULL,
       caption = cap) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), axis.text.y = element_blank())

# 2. By ward: RPP vs. non-RPP median income (dumbbell) + RPP share of street length ------
by_ward <- d |>
  group_by(ward, rpp_lab) |>
  summarise(med = wmed(bg_mhhi, len_m), km = sum(len_m) / 1000, .groups = "drop") |>
  group_by(ward) |>
  mutate(rpp_share = sum(km[rpp_lab == "RPP block"]) / sum(km)) |>
  ungroup() |>
  mutate(ward = reorder(ward, -as.integer(sub("Ward ", "", ward))))

p2 <- ggplot(by_ward, aes(med, ward)) +
  geom_line(aes(group = ward), color = "#c2c2c2", linewidth = 1) +
  geom_point(aes(color = rpp_lab), size = 3.2) +
  geom_text(data = distinct(by_ward, ward, rpp_share),
            aes(x = Inf, y = ward, label = paste0(percent(rpp_share, 1), " RPP")),
            hjust = 1.05, size = 3.3, color = "grey35", inherit.aes = FALSE) +
  scale_x_continuous(labels = dollar_format(scale = 1e-3, suffix = "k"), expand = expansion(mult = c(0.05, 0.18))) +
  scale_color_manual(values = pal) +
  labs(title = "Median block-group income on RPP vs. non-RPP blocks, by ward",
       subtitle = "Right column: share of each ward's street length that is RPP",
       x = "Length-weighted median of block-group median HH income", y = NULL, color = NULL, caption = cap) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())

# 3. RPP coverage by neighborhood income decile ---------------------------------------
dec <- d |>
  mutate(decile = ntile(bg_mhhi, 10)) |>
  group_by(decile) |>
  summarise(rpp_share = sum(len_m[rpp]) / sum(len_m),
            lab = paste0(dollar(min(bg_mhhi), scale = 1e-3, suffix = "k"), "–",
                         dollar(max(bg_mhhi), scale = 1e-3, suffix = "k")),
            .groups = "drop")

p3 <- ggplot(dec, aes(factor(decile), rpp_share)) +
  geom_col(fill = "#257de0", width = 0.7) +
  geom_text(aes(label = percent(rpp_share, 1)), vjust = -0.4, size = 3.3) +
  scale_x_discrete(labels = dec$lab) +
  scale_y_continuous(labels = percent, limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Share of street length with RPP, by income decile of surrounding block groups",
       x = "Block-group median HH income decile (lowest → highest)", y = "RPP share of street length",
       caption = cap) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 35, hjust = 1))


p1; p2; p3
# ggsave("rpp_income_density.png", p1, width = 9, height = 5.5, dpi = 300, bg = "white")
# ggsave("rpp_income_by_ward.png",  p2, width = 9, height = 5.5, dpi = 300, bg = "white")
# ggsave("rpp_share_by_decile.png", p3, width = 9, height = 5.5, dpi = 300, bg = "white")