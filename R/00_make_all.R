# ==========================
# Load environment variables FIRST
# ==========================
readRenviron(".env")
# ==========================
# NOW load config (creates PROJECT_PATH, YEAR, etc.)
# ==========================
source("config/config.R") # <-- FIXED (no PROJECT_PATH used here)

# ==========================
# Libraries
# ==========================
libs <- c(
  "DBI",
  "odbc",
  "dotenv",
  "ggplot2",
  "dplyr",
  "readxl",
  "tidyr",
  "tibble",
  "parallel",
  "forcats",
  "cowplot",
  "lubridate",
  "purrr",
  "broom",
  "readr",
  "fs",
  "stringr",
  "magick",
  "png",
  "grid",
  "ggnewscale",
  "scales",
  "trend",
  "NADA",
  "extrafont",
  "rmarkdown"
)

invisible(lapply(libs, library, character.only = TRUE))

# ==========================
# Source helper scripts
# ==========================
source(file.path("R", "theme.R"))
source(file.path("R", "01_data_reformat.R"))
source(file.path("R", "02_mannkendall.R"))
source(file.path("R", "03_chl_tp_secchi.R"))
source(file.path("R", "03-5_monthly_tp_chl_plots.R"))
source(file.path("R", "04_pH_cond.R"))
source(file.path("R", "04-5_monthly_pH_cond.R"))
source(file.path("R", "05_temp_DO.R"))
source(file.path("R", "06_plankton.R"))
source(file.path("R", "06-5_monthly_phytoplankton.R"))
source(file.path("R", "06-55_monthly_zooplankton.R"))
source(file.path("R", "07_CYA_table.R"))
source(file.path("R", "08_report_gen.R"))

# ====================
# Reformatting data
# ====================
message("Reformatting data...")
processed <- data_reformat(INPUT_PATH)

data_long <- processed$data_long
data_wide <- processed$data_wide
data_year_median <- processed$data_year_median
data_plot <- processed$data_plot
data_monthly <- processed$data_monthly
data_current_year_points <- processed$data_current_year_points

# ==========================
# Mann-Kendall
# ==========================
message("Running Mann-Kendall...")
run_vlap_mannkendall(data_year_median, MK_PATH, TABLE_PATH)
message("Done running Mann-Kendall.")

# ==========================
# Plot generation
# ==========================
message("Generating plots...")

## Historical plots

make_chl_tp_secchi(
  data_plot,
  INPUT_PATH,
  file.path(OUTPUT_PATH, "chl_tp_secchi")
)

make_pH_conduc(
  data_plot,
  INPUT_PATH,
  file.path(OUTPUT_PATH, "pH_conduc")
)

make_plankton(
  INPUT_PATH = INPUT_PATH,
  OUTPUT_PATH = file.path(OUTPUT_PATH, "plankton")
)

# ==========================
# Monthly plots
# ==========================

make_temp_DO(
  INPUT_PATH,
  file.path(OUTPUT_PATH, "temp_DO")
)

make_chl_tp_secchi_monthly(
  data_monthly = data_monthly,
  OUTPUT_BASE = OUTPUT_BASE
)

make_pH_conduc_monthly(
  data_monthly = data_monthly,
  OUTPUT_BASE = OUTPUT_BASE
)

make_plankton_monthly(
  INPUT_PATH = INPUT_PATH,
  OUTPUT_PATH = OUTPUT_PATH
)

make_zooplankton_monthly(
  INPUT_PATH = INPUT_PATH,
  OUTPUT_PATH = OUTPUT_PATH
)

message("All plots completed.")

# ==========================
# CYA tables
# ==========================
message("Exporting CYA tables...")
CYA_updated <- make_CYA_table(
  data_long = data_long,
  TABLE_PATH = TABLE_PATH,
  INPUT_PATH = INPUT_PATH,
  YEAR = YEAR
)
message("All tables exported.")

# ==========================
# Reports
# ==========================
message("Starting report generation...")
report_gen()
message("All reports generated.")
