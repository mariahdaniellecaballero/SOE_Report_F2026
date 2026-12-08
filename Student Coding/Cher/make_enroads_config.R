required <- c("dplyr", "readr")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install packages first: install.packages(c(",
       paste(sprintf('"%s"', missing), collapse = ", "), "))")
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_dir <- dirname(gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE))
candidates <- c(script_dir, getwd(), file.path(getwd(), "Student Coding", "Cher"))
project_dir <- candidates[file.exists(file.path(candidates, "make_figures.R"))][1]
if (is.na(project_dir)) stop("Set the working directory to the project or Student Coding/Cher")
data_dir <- file.path(project_dir, "data")

# Yale climate oppinions
norfolk <- read_csv(file.path(data_dir, "Yale_2025_Norfolk_policy_support.csv"),
                    comment = "#", show_col_types = FALSE)

# Convert Yale climate opinions to EN-ROADS weights
sliders <- tribble(
  ~id,   ~slider,                                                  ~status_quo, ~strongest, ~step,
  "520", "Renewables: taxes minus subsidies (% of cost)",               -25,     -100,       1,
  "516", "Coal: taxes minus subsidies (% of price)",                    -30,      200,       1,
  "517", "Oil: taxes minus subsidies (% of price)",                      15,      200,       1,
  "518", "Natural gas: taxes minus subsidies (% of price)",             -30,      200,       1,
  "39",  "Carbon price ($/ton CO2)",                                      5,      250,       1,
  "373", "Electric transport subsidy (% of purchase cost)",               7,       50,       1,
  "50",  "Energy efficiency of new transport (%/year)",                 0.5,        3,     0.1,
  "375", "Electric buildings and industry subsidy (% of purchase cost)",  0,       50,       1
)

questions <- tribble(
  ~id,   ~variable,           ~side,
  "520", "fundrenewables",    "support",
  "520", "generaterenewable", "support",
  "520", "suppsolar",         "support",
  "520", "suppwind",          "support",
  "516", "regulate",          "support",
  "516", "drillfossilfuel",   "support",
  "517", "drillfossilfuel",   "support",
  "517", "drillanwr",         "oppose",
  "517", "drilloffshore",     "oppose",
  "518", "drillfossilfuel",   "support",
  "518", "drilloffshore",     "oppose",
  "39",  "reducetax",         "support",
  "373", "rebates",           "support",
  "50",  "rebates",           "support",
  "375", "transitioneconomy", "support"
)

shares <- questions |>
  left_join(norfolk, by = "variable") |>
  mutate(share = if_else(side == "oppose", oppose, support) / 100) |>
  group_by(id) |>
  summarise(questions = paste(variable, collapse = ", "), share = mean(share))
if (anyNA(shares$share)) stop("A Yale question is missing from the policy support CSV")

settings <- sliders |>
  left_join(shares, by = "id") |>
  mutate(value = round(round((status_quo + share * (strongest - status_quo)) / step) * step, 1),
         share = round(share, 4))

link <- paste0("https://en-roads.climateinteractive.org/scenario.html?v=26.11.0&",
               paste0("p", settings$id, "=", settings$value, collapse = "&"))

out_file <- file.path(data_dir, "Norfolk_EnROADS_settings_derived.csv")
writeLines(paste("# En-ROADS link:", link), out_file)
write_csv(settings, out_file, append = TRUE, col_names = TRUE)

print(select(settings, slider, questions, share, status_quo, value), n = Inf, width = Inf)
cat("\nEn-ROADS link:\n", link, "\n", sep = "")
