required <- c("ggplot2", "ggsketch", "dplyr", "readr", "tidyr", "patchwork",
              "readxl", "sysfonts", "showtext")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install packages first: install.packages(c(",
       paste(sprintf('"%s"', missing), collapse = ", "), "))")
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(ggsketch)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(patchwork)
})

file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_dir <- dirname(gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE))
candidates <- c(script_dir, getwd(), file.path(getwd(), "Student Coding", "Cher"))
project_dir <- candidates[file.exists(file.path(candidates, "make_figures.R"))][1]
if (is.na(project_dir)) stop("Set the working directory to the project or Student Coding/Cher")

data_dir <- file.path(project_dir, "data")
fig_dir <- file.path(project_dir, "figures")

borrowed <- c(
  "input_file", "soe_colors", "theme_soe", "save_figure",
  "yale_fields", "yale_labels", "yale", "regional_colors",
  "read_noaa", "temp", "precip", "sunshine_file", "sunshine_dual", "precip_dual",
  "smooth_15", "sunshine_to_precip"
)
shared <- paste0("^(", paste(borrowed, collapse = "|"), ") <-|^(sysfonts|showtext)::")
for (expr in parse(file.path(project_dir, "make_figures.R"), encoding = "UTF-8")) {
  if (grepl(shared, deparse(expr)[[1]])) eval(expr)
}

forest <- soe_colors[["forest"]]
blue <- soe_colors[["blue"]]
red <- soe_colors[["red"]]
orange <- soe_colors[["orange"]]

# SOE Fall 2026 Theme
theme_soe_sketch <- theme_soe() +
  theme(
    panel.border = element_sketch_rect(color = forest, fill = NA, linewidth = 0.5,
                                       roughness = 0.3, seed = 4L),
    strip.background = element_sketch_rect(color = forest, fill = NA, linewidth = 0.5,
                                           roughness = 0.3, seed = 9L),
    panel.grid.major = element_sketch_line(color = "grey92", roughness = 0.3,
                                           n_passes = 1L, seed = 3L),
    strip.clip = "off"
  )

# Donovan School Votes on Policies

votes <- read_csv(input_file("Donovan_Climate_Votes.csv"), show_col_types = FALSE) |>
  mutate(policy = reorder(Policy, Yes)) |>
  pivot_longer(c(No, Yes), names_to = "vote", values_to = "kids") |>
  mutate(side = if_else(vote == "Yes", 1, -1))

hatch_key <- function(data, params, size) {
  sketch_polygon_grob(
    x = c(0.08, 0.92, 0.92, 0.08), y = c(0.08, 0.08, 0.92, 0.92),
    roughness = 0.3, hachure_angle = params$hachure_angle, hachure_gap = 0.055,
    fill_weight = 0.7, seed = 2L,
    fill_gp = grid::gpar(col = data$fill, lineend = "round"),
    outline_gp = grid::gpar(col = data$colour, lwd = 0.6 * .pt)
  )
}

p_votes <- ggplot(votes, aes(policy, side * kids)) +
  geom_sketch_col(
    aes(fill = vote, color = vote),
    position = "identity", width = 0.6, linewidth = 0.6,
    roughness = 0.5, bowing = 0.6, hachure_gap = 0.06, fill_weight = 0.7,
    seed = 1L, key_glyph = hatch_key
  ) +
  annotate_sketch("segment", x = 0.4, xend = 6.6, y = 0, yend = 0, color = forest,
                  linewidth = 0.5, roughness = 0.3, seed = 6L) +
  coord_flip(clip = "off") +
  scale_fill_manual(values = c("No" = red, "Yes" = blue)) +
  scale_color_manual(values = c("No" = red, "Yes" = blue)) +
  scale_y_continuous(breaks = seq(-20, 40, 10), labels = abs) +
  labs(x = NULL, y = "Number of votes", fill = NULL, color = NULL) +
  facet_wrap(~ "Climate Opinions") +
  theme_soe_sketch +
  theme(panel.grid.major.y = element_blank())

# Emissions data and figures
read_emissions <- function(filename) {
  read_csv(input_file(filename), comment = "#", show_col_types = FALSE) |>
    select(year = Year, baseline = Baseline, scenario = `Current Scenario`)
}

emissions_panel <- function(emissions, scenario_label) {
  split_year <- max(emissions$year[emissions$baseline == emissions$scenario])
  sketched <- filter(emissions, year %% 5 == 0 | year == split_year)
  future <- filter(sketched, year >= split_year)

  ggplot(sketched, aes(year)) +
    geom_sketch_ribbon(
      data = future, aes(ymin = scenario, ymax = baseline),
      fill = blue, alpha = 0.4, color = NA,
      roughness = 0.3, hachure_gap = 0.055, fill_weight = 0.5, seed = 2L
    ) +
    geom_sketch_line(aes(y = baseline, color = "Baseline"), linewidth = 1,
                     roughness = 0.6, bowing = 0.6, seed = 5L) +
    geom_sketch_line(aes(y = scenario, color = scenario_label), data = future,
                     linewidth = 1, roughness = 0.6, bowing = 0.6, seed = 8L) +
    coord_cartesian(clip = "off") +
    scale_color_manual(values = c("Baseline" = forest, setNames(blue, scenario_label))) +
    scale_x_continuous(breaks = seq(2000, 2100, 20), expand = expansion(mult = 0.03)) +
    scale_y_continuous(limits = c(0, 80), breaks = seq(0, 80, 20)) +
    labs(x = "Year", y = "Gigatons CO2 equivalent/year", color = NULL) +
    facet_wrap(~ "Future Greenhouse Gas Net Emissions") +
    theme_soe_sketch
}

p_emissions <- emissions_panel(read_emissions("GHG_Net_Emissions_2000-2100.csv"),
                               "With Policy Changes")

save_figure(p_votes + p_emissions + plot_layout(widths = c(1, 1.4)),
            "donovan_decisions", width = 10.5, height = 4.6)

# Yale climate opinions

yale_bars <- Map(function(place, offset, angle) {
  geom_sketch_col(
    aes(fill = geography, color = geography),
    data = filter(yale, geography == place),
    position = position_nudge(x = offset), width = 0.2, linewidth = 0.5,
    roughness = 0.35, bowing = 0.2, hachure_angle = angle, hachure_gap = 0.04,
    fill_weight = 0.55, seed = 1L, key_glyph = hatch_key
  )
}, levels(yale$geography), c(-0.26, 0, 0.26), c(135, 90, 45))

p_yale_sketch <- ggplot(yale, aes(metric, percent)) +
  yale_bars +
  coord_flip(clip = "off") +
  scale_fill_manual(values = regional_colors) +
  scale_color_manual(values = regional_colors) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20),
                     labels = scales::label_number(suffix = "%", accuracy = 1)) +
  labs(x = NULL, y = "Respondents with belief (%)", fill = NULL, color = NULL) +
  facet_wrap(~ "Climate Change Opinions") +
  theme_soe_sketch +
  theme(panel.grid.major.y = element_blank())

save_figure(p_yale_sketch, "yale_regional_sketch", width = 10.5, height = 7.8)

# NOAA temperatures

p_temp_sketch <- ggplot(temp, aes(year, value)) +
  geom_sketch_line(color = red, linewidth = 0.85, roughness = 1, bowing = 1, seed = 10L) +
  coord_cartesian(clip = "off") +
  scale_x_continuous(breaks = seq(1900, 2020, 20)) +
  scale_y_continuous(labels = scales::label_number(accuracy = 1)) +
  labs(x = "Year", y = "Temperature (°F)") +
  facet_wrap(~ "Changes in Average Daily High") +
  theme_soe_sketch

save_figure(p_temp_sketch, "temperature_sketch")

trends <- bind_rows(
  transmute(precip_dual, year, series = "Precipitation", value = trend),
  transmute(sunshine_dual, year, series = "Sunshine", value = sunshine_to_precip(trend))
) |>
  filter(!is.na(value))

p_precip_sunshine_sketch <- ggplot() +
  geom_sketch_line(data = precip_dual, aes(year, value), color = blue, alpha = 0.5,
                   linewidth = 0.6, medium = "pencil", seed = 11L) +
  geom_sketch_line(data = sunshine_dual, aes(year, sunshine_to_precip(percent_possible)),
                   color = orange, alpha = 0.5, linewidth = 0.6, medium = "pencil", seed = 12L) +
  geom_sketch_line(aes(year, value, color = series), data = trends,
                   linewidth = 0.95, roughness = 1, bowing = 1, seed = 14L) +
  coord_cartesian(clip = "off") +
  scale_color_manual(values = c("Precipitation" = blue, "Sunshine" = orange),
                     breaks = c("Precipitation", "Sunshine")) +
  scale_x_continuous(limits = c(1898, 2027), breaks = seq(1900, 2020, 20),
                     expand = expansion(mult = 0)) +
  scale_y_continuous(
    limits = c(35, 61), breaks = seq(35, 60, 5),
    name = "Annualized precipitation (inches)",
    sec.axis = sec_axis(~ (. - 35) * (63 - 45) / (61 - 35) + 45, breaks = seq(46, 62, 2),
                        name = "Bright sunshine (% possible)"),
    expand = expansion(mult = 0)
  ) +
  labs(x = "Year", color = NULL) +
  facet_wrap(~ "Changes in Precipitation and Sunshine") +
  theme_soe_sketch +
  theme(
    axis.title.y.left = element_text(color = forest),
    axis.text.y.left = element_text(color = forest),
    axis.title.y.right = element_text(color = forest),
    axis.text.y.right = element_text(color = forest)
  )

save_figure(p_precip_sunshine_sketch, "precipitation_sunshine_sketch", width = 10.5, height = 4.6)

p_norfolk_emissions <- emissions_panel(read_emissions("Norfolk_GHG_Net_Emissions_2000-2100.csv"),
                                       "With Policy Changes")

save_figure(p_norfolk_emissions, "norfolk_emissions", width = 5.01, height = 4.45)
