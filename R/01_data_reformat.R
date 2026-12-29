data_reformat <- function(INPUT_PATH) {
  # Load the SQL pull data, update annually
  data <- read.csv(file.path(
    INPUT_PATH,
    paste0("VLAP_alldata", YEAR, ".csv")
  ))

  ## DEFINING OBJECTS ----------------------------------------------------------

  # Define the parameters relevant for VLAP
  params_keep <- c(
    "ALKALINITY, CARBONATE AS CACO3",
    "ALKALINITY, TOTAL",
    "APPARENT COLOR",
    "CHLORIDE",
    "CHLOROPHYLL A, UNCORRECTED FOR PHEOPHYTIN",
    "ESCHERICHIA COLI",
    "GRAN ACID NEUTRALIZING CAPACITY",
    "PH",
    "PHOSPHORUS AS P",
    "SECCHI DISK TRANSPARENCY",
    "SPECIFIC CONDUCTANCE",
    "CONDUCTIVITY",
    "TURBIDITY"
  )

  # Stations where CHL is composite but all other parameters are epi
  epi_override_stations <- c(
    "SUNSUN010",
    "SUNSUN020",
    "SUNSUN030",
    "SUNSUN040",
    "SUNSUN050",
    "SUNSUN060",
    "SUNSUN070",
    "SUNSUN080",
    "SUNSUN090",
    "SUNSUN1001",
    "SUNSUN110"
  )

  # Map lakes with old station IDs to standardized IDs and names
  station_map <- list(
    STATIONID = c(
      "ROCHLSVLAPD",
      "ROCHLSD",
      "PEMMERVLAPD",
      "PEMMERD",
      "SPEGROVLAPD",
      "SPEGROD"
    ),
    new_id = c(
      "ROCHLSVLAPD",
      "ROCHLSVLAPD",
      "PEMMERVLAPD",
      "PEMMERVLAPD",
      "SPEGROVLAPD",
      "SPEGROVLAPD"
    ),
    statname = c(
      "ROCKY POND-DEEP SPOT",
      "ROCKY POND-DEEP SPOT",
      "PEMIGEWASSET LAKE-DEEP SPOT",
      "PEMIGEWASSET LAKE-DEEP SPOT",
      "SPECTACLE POND-DEEP SPOT",
      "SPECTACLE POND-DEEP SPOT"
    )
  )

  # Define depth-specific parameter codes
  depth_params <- list(
    alk = c(
      "EPILIMNION" = "alk_epi",
      "METALIMNION" = "alk_meta",
      "HYPOLIMNION" = "alk_hypo"
    ),
    chl = c(
      "COMPOSITE" = "CHL_comp"
    ),
    SPCD = c(
      "EPILIMNION" = "SPCD_epi",
      "METALIMNION" = "SPCD_meta",
      "HYPOLIMNION" = "SPCD_hypo"
    ),
    PH = c(
      "EPILIMNION" = "PH_epi",
      "METALIMNION" = "PH_meta",
      "HYPOLIMNION" = "PH_hypo"
    ),
    TP = c(
      "EPILIMNION" = "TP_epi",
      "METALIMNION" = "TP_meta",
      "HYPOLIMNION" = "TP_hypo"
    ),
    color = c(
      "EPILIMNION" = "color_epi",
      "METALIMNION" = "color_meta",
      "HYPOLIMNION" = "color_hypo"
    ),
    turb = c(
      "EPILIMNION" = "turb_epi",
      "METALIMNION" = "turb_meta",
      "HYPOLIMNION" = "turb_hypo"
    ),
    chloride = c(
      "EPILIMNION" = "chloride_epi",
      "METALIMNION" = "chloride_meta",
      "HYPOLIMNION" = "chloride_hypo"
    )
  )

  lake_depths <- c("EPILIMNION", "METALIMNION", "HYPOLIMNION", "COMPOSITE")

  ## DATA CLEANING -------------------------------------------------------------

  # Remove invalid records, non-final results, and PROFILE activities
  data <- data |>
    dplyr::filter(
      VALID != "N",
      RESULTSTATUS == "FINAL",
      !stringr::str_detect(
        ACTIVITYID,
        regex("^PROFILE", ignore_case = TRUE)
      )
    )

  data_long <- data |>
    dplyr::select(
      STATIONID,
      STATNAME,
      TOWN,
      RELLAKE,
      ACTIVITYID,
      DEPTHZONE,
      DEPTH,
      STARTDATE,
      WSHEDPARMNAME,
      NUMRESULT,
      TEXTRESULT,
      QUALIFIER,
      DETLIM,
      ANALYTICALMETHOD,
      CURRENT_TROPHIC_STATUS,
      BEST_TROPHIC_CLASS,
      ACTCMTS,
      RESULTCMT
    ) |>
    dplyr::filter(
      WSHEDPARMNAME %in% params_keep,
      !stringr::str_detect(STATIONID, "-GEN")
    ) |>
    dplyr::mutate(
      # Standardize station IDs and names
      idx = match(STATIONID, station_map$STATIONID),
      STATIONID = ifelse(
        !is.na(idx),
        station_map$new_id[idx],
        STATIONID
      ),
      STATNAM = ifelse(
        !is.na(idx),
        station_map$statname[idx],
        stringr::str_trim(toupper(STATNAME))
      ),

      # Clean depth zones
      DEPTHZONE = na_if(trimws(DEPTHZONE), ""),
      DEPTHZONE = case_when(
        DEPTHZONE == "UPPER" ~ "EPILIMNION",
        DEPTHZONE == "LOWER" ~ "HYPOLIMNION",
        TRUE ~ DEPTHZONE
      ),

      # KEZSUTD CHL composite fix
      DEPTHZONE = case_when(
        STATIONID == "KEZSUTD" &
          WSHEDPARMNAME == "CHLOROPHYLL A, UNCORRECTED FOR PHEOPHYTIN" &
          is.na(DEPTHZONE) ~ "COMPOSITE",
        TRUE ~ DEPTHZONE
      ),

      # SUNSUN override logic
      DEPTHZONE = case_when(
        STATIONID %in%
          epi_override_stations &
          WSHEDPARMNAME == "CHLOROPHYLL A, UNCORRECTED FOR PHEOPHYTIN" ~
          "COMPOSITE",

        STATIONID %in%
          epi_override_stations &
          WSHEDPARMNAME != "CHLOROPHYLL A, UNCORRECTED FOR PHEOPHYTIN" ~
          "EPILIMNION",

        TRUE ~ DEPTHZONE
      ),

      # Assign param_depth
      param_depth = case_when(
        # Chlorophyll
        WSHEDPARMNAME == "CHLOROPHYLL A, UNCORRECTED FOR PHEOPHYTIN" &
          DEPTHZONE == "COMPOSITE" ~ depth_params$chl["COMPOSITE"],

        # Alkalinity
        (grepl("ALKALINITY", WSHEDPARMNAME, ignore.case = TRUE) |
          WSHEDPARMNAME == "GRAN ACID NEUTRALIZING CAPACITY") &
          DEPTHZONE %in% names(depth_params$alk) ~
          depth_params$alk[DEPTHZONE],

        # Secchi
        WSHEDPARMNAME == "SECCHI DISK TRANSPARENCY" &
          ANALYTICALMETHOD == "SECCHI-SCOPE" ~ "SECCHI",

        WSHEDPARMNAME == "SECCHI DISK TRANSPARENCY" &
          ANALYTICALMETHOD != "SECCHI-SCOPE" ~ "SECCHI_NVS",

        # Depth-resolved lake parameters
        WSHEDPARMNAME %in%
          c(
            "SPECIFIC CONDUCTANCE",
            "CONDUCTIVITY"
          ) &
          DEPTHZONE %in% names(depth_params$SPCD) ~
          depth_params$SPCD[DEPTHZONE],

        WSHEDPARMNAME == "PH" &
          DEPTHZONE %in% names(depth_params$PH) ~
          depth_params$PH[DEPTHZONE],

        WSHEDPARMNAME == "PHOSPHORUS AS P" &
          DEPTHZONE %in% names(depth_params$TP) ~
          depth_params$TP[DEPTHZONE],

        WSHEDPARMNAME == "APPARENT COLOR" &
          DEPTHZONE %in% names(depth_params$color) ~
          depth_params$color[DEPTHZONE],

        WSHEDPARMNAME == "TURBIDITY" &
          DEPTHZONE %in% names(depth_params$turb) ~
          depth_params$turb[DEPTHZONE],

        WSHEDPARMNAME == "CHLORIDE" &
          DEPTHZONE %in% names(depth_params$chloride) ~
          depth_params$chloride[DEPTHZONE],

        # Tributaries
        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME %in%
            c(
              "SPECIFIC CONDUCTANCE",
              "CONDUCTIVITY"
            ) ~ "SPCD_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "PH" ~ "PH_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "PHOSPHORUS AS P" ~ "TP_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "APPARENT COLOR" ~ "color_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "TURBIDITY" ~ "turb_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "CHLORIDE" ~ "chloride_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME == "ESCHERICHIA COLI" ~ "ecoli_trib",

        (is.na(DEPTHZONE) | !(DEPTHZONE %in% lake_depths)) &
          !grepl("DEEP", STATNAME, ignore.case = TRUE) &
          WSHEDPARMNAME %in%
            c(
              "ALKALINITY, TOTAL",
              "ALKALINITY, CARBONATE AS CACO3",
              "GRAN ACID NEUTRALIZING CAPACITY"
            ) ~ "alk_trib",

        TRUE ~ NA_character_
      ),

      # Numeric handling
      NUMRESULT = case_when(
        param_depth %in%
          c(
            "TP_epi",
            "TP_meta",
            "TP_hypo",
            "TP_trib"
          ) &
          (QUALIFIER == "<" | TEXTRESULT == "ND" | NUMRESULT < 0.005) ~
          0.0025,

        QUALIFIER == "<" & !is.na(DETLIM) & NUMRESULT <= DETLIM ~
          DETLIM / 2,

        QUALIFIER == "<" & is.na(DETLIM) ~
          NUMRESULT / 2,

        TRUE ~ NUMRESULT
      ),

      NUMRESULT = if_else(
        param_depth %in%
          c(
            "TP_epi",
            "TP_meta",
            "TP_hypo",
            "TP_trib"
          ),
        NUMRESULT * 1000,
        NUMRESULT
      ),

      STARTDATE = as.Date(STARTDATE, format = "%d-%b-%y"),
      year = lubridate::year(STARTDATE)
    ) |>
    # Drop Sunapee samples where they sampled "1m off the bottom"
    dplyr::filter(
      !(stringr::str_detect(STATIONID, "SUNSUN") &
        stringr::str_detect(STATNAM, "DEEP") &
        WSHEDPARMNAME == "PHOSPHORUS AS P" &
        is.na(DEPTHZONE))
    ) |>
    # Average duplicates when station, date, depth, and param_depth match
    dplyr::group_by(
      STARTDATE,
      STATIONID,
      DEPTH,
      param_depth
    ) |>
    dplyr::summarise(
      NUMRESULT = if (all(is.na(NUMRESULT))) {
        NA_real_
      } else {
        mean(NUMRESULT, na.rm = TRUE)
      },
      dplyr::across(-NUMRESULT, dplyr::first),
      .groups = "drop"
    )

  ## REPORTING PERIOD ----------------------------------------------------------

  report_start <- as.Date(paste0(YEAR, "-05-01"))
  report_end <- as.Date(paste0(YEAR, "-10-01"))

  # Keep all records for lakes that have data in the current YEAR
  lake_years <- data_long |>
    dplyr::filter(
      STARTDATE >= report_start,
      STARTDATE < report_end
    ) |>
    dplyr::distinct(RELLAKE)

  data_long <- data_long |>
    dplyr::semi_join(lake_years, by = "RELLAKE")

  ## CURRENT YEAR MONTHLY DATA -------------------------------------------------

  data_monthly <- data_long |>
    dplyr::filter(
      STARTDATE >= report_start,
      STARTDATE < report_end
    ) |>
    dplyr::mutate(
      month = lubridate::month(STARTDATE),
      month_name = lubridate::month(
        STARTDATE,
        label = TRUE,
        abbr = FALSE
      )
    ) |>
    dplyr::select(
      RELLAKE,
      STATIONID,
      TOWN,
      STATNAM,
      STARTDATE,
      year,
      month,
      month_name,
      DEPTHZONE,
      DEPTH,
      WSHEDPARMNAME,
      param_depth,
      NUMRESULT,
      TEXTRESULT,
      QUALIFIER,
      DETLIM,
      ANALYTICALMETHOD,
      CURRENT_TROPHIC_STATUS,
      BEST_TROPHIC_CLASS,
      ACTCMTS,
      RESULTCMT
    )

  ## CURRENT YEAR INDIVIDUAL DATA POINTS --------------------------------------

  data_current_year_points <- data_long |>
    dplyr::filter(
      STARTDATE >= report_start,
      STARTDATE < report_end
    ) |>
    dplyr::select(
      STATIONID,
      STATNAM,
      TOWN,
      RELLAKE,
      DEPTHZONE,
      DEPTH,
      STARTDATE,
      ACTIVITYID,
      param_depth,
      NUMRESULT
    ) |>
    dplyr::mutate(
      parameter = dplyr::case_when(
        stringr::str_detect(param_depth, "^color_") ~ "Color",
        stringr::str_detect(param_depth, "^chloride_") ~ "Cl",
        param_depth == "CHL_comp" ~ "Chl-a",
        stringr::str_detect(param_depth, "^alk_") ~ "ANC",
        stringr::str_detect(param_depth, "^PH_") ~ "PH",
        stringr::str_detect(param_depth, "^TP_") ~ "TP",
        param_depth == "SECCHI_NVS" ~ "Trans. (NVS)",
        param_depth == "SECCHI" ~ "Trans. (VS)",
        stringr::str_detect(param_depth, "^SPCD_") ~ "Cond",
        stringr::str_detect(param_depth, "^turb_") ~ "Turb",
        TRUE ~ NA_character_
      ),

      # Shorten depth zone names
      Zone = dplyr::recode(
        DEPTHZONE,
        "EPILIMNION" = "Epi",
        "HYPOLIMNION" = "Hypo",
        "METALIMNION" = "Meta",
        "COMPOSITE" = "Comp",
        .default = DEPTHZONE
      )
    ) |>
    dplyr::filter(!is.na(parameter)) |>
    tidyr::pivot_wider(
      id_cols = c(
        STATIONID,
        STATNAM,
        TOWN,
        RELLAKE,
        Zone,
        DEPTH,
        STARTDATE,
        ACTIVITYID
      ),
      names_from = parameter,
      values_from = NUMRESULT
    ) |>
    dplyr::select(
      STATIONID,
      STATNAM,
      Zone,
      DEPTH,
      STARTDATE,
      ACTIVITYID,
      Color,
      Cl,
      `Chl-a`,
      ANC,
      PH,
      TP,
      `Trans. (NVS)`,
      `Trans. (VS)`,
      Cond,
      Turb,
      dplyr::everything()
    ) |>
    dplyr::rename(
      `Station ID` = STATIONID,
      `Station Name` = STATNAM,
      `Depth Zone` = Zone,
      Depth = DEPTH,
      Date = STARTDATE,
      `Activity ID` = ACTIVITYID
    ) |>
    dplyr::mutate(
      station_order = dplyr::if_else(
        stringr::str_detect(
          stringr::str_to_upper(`Station Name`),
          "DEEP SPOT"
        ),
        1L,
        2L
      ),

      zone_order = dplyr::case_when(
        `Depth Zone` == "Comp" ~ 1L,
        `Depth Zone` == "Epi" ~ 2L,
        `Depth Zone` == "Meta" ~ 3L,
        `Depth Zone` == "Hypo" ~ 4L,
        TRUE ~ 5L
      )
    ) |>
    dplyr::arrange(
      station_order,
      `Station ID`,
      zone_order,
      Date,
      Depth
    ) |>
    dplyr::select(-station_order, -zone_order)

  ## STANDARDIZE LAKE AND TOWN ASSIGNMENTS -------------------------------------

  # Read station-to-lake mapping
  LAKEMAP <- read.csv(
    file.path(INPUT_PATH, "LAKEMAP_final.csv"),
    stringsAsFactors = FALSE
  )

  # Apply LAKEMAP lake assignments
  data_current_year_points <- data_current_year_points |>
    dplyr::left_join(
      LAKEMAP |>
        dplyr::select(
          STATIONID,
          lake = RELLAKE
        ),
      by = c("Station ID" = "STATIONID")
    ) |>
    dplyr::mutate(
      RELLAKE = dplyr::if_else(
        !is.na(lake),
        lake,
        RELLAKE
      )
    ) |>
    dplyr::select(-lake)

  # Create station prefix for identifying stations with multiple towns
  data_current_year_points <- data_current_year_points |>
    dplyr::mutate(
      STN_PREFIX = stringr::str_sub(`Station ID`, 1, 6),

      # Special handling for Long Pond
      TOWN = dplyr::if_else(
        RELLAKE == "LONG POND" &
          TOWN %in% c("PELHAM", "DRACUT"),
        "PELHAM",
        TOWN
      )
    )

  # Identify the dominant town for each lake and station prefix
  dominant_town <- data_current_year_points |>
    dplyr::group_by(RELLAKE, STN_PREFIX) |>
    dplyr::count(TOWN, sort = TRUE) |>
    dplyr::slice_max(n, n = 1) |>
    dplyr::ungroup() |>
    dplyr::select(
      RELLAKE,
      STN_PREFIX,
      DOM_TOWN = TOWN
    )

  # Assign the dominant town to each station
  data_current_year_points <- data_current_year_points |>
    dplyr::left_join(
      dominant_town,
      by = c("RELLAKE", "STN_PREFIX")
    ) |>
    dplyr::mutate(
      TOWN = DOM_TOWN
    ) |>
    dplyr::select(-STN_PREFIX, -DOM_TOWN)

  ## WIDE FORMAT ---------------------------------------------------------------

  data_wide <- data_long |>
    dplyr::select(
      RELLAKE,
      STATIONID,
      TOWN,
      STATNAM,
      ACTIVITYID,
      STARTDATE,
      DEPTH,
      param_depth,
      NUMRESULT,
      DEPTHZONE
    ) |>
    dplyr::filter(
      !is.na(param_depth),

      # SUNSUN stations: only retain composite chlorophyll
      !(stringr::str_starts(STATIONID, "SUNSUN") &
        param_depth == "CHL_comp" &
        DEPTHZONE != "COMPOSITE")
    ) |>
    tidyr::pivot_wider(
      id_cols = c(
        RELLAKE,
        STATIONID,
        TOWN,
        STATNAM,
        ACTIVITYID,
        STARTDATE,
        DEPTH
      ),
      names_from = param_depth,
      values_from = NUMRESULT
    ) |>
    dplyr::select(where(~ !all(is.na(.x)))) |>
    dplyr::mutate(
      STARTDATE = as.Date(STARTDATE, format = "%d-%b-%y"),
      year = lubridate::year(STARTDATE)
    ) |>
    (\(df) df[df$RELLAKE %in% df$RELLAKE[df$year == YEAR], ])() |>
    dplyr::filter(
      year != YEAR |
        (STARTDATE >= report_start &
          STARTDATE < report_end)
    )

  ## ANNUAL MEDIANS ------------------------------------------------------------

  data_year_median <- data_wide |>
    tidyr::pivot_longer(
      cols = -c(
        RELLAKE,
        STATIONID,
        TOWN,
        STATNAM,
        ACTIVITYID,
        STARTDATE,
        DEPTH,
        year
      ),
      names_to = "parameter",
      values_to = "value"
    ) |>
    dplyr::group_by(
      RELLAKE,
      STATIONID,
      TOWN,
      STATNAM,
      year,
      parameter
    ) |>
    dplyr::summarise(
      value = median(value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      id_cols = c(
        RELLAKE,
        STATIONID,
        TOWN,
        STATNAM,
        year
      ),
      names_from = parameter,
      values_from = value
    )

  ## PLOTTING FILTER -----------------------------------------------------------

  lake_start_years <- tibble::tibble(
    STATIONID = c(
      "ANGSDND",
      "COUKIND",
      "CRYMAND",
      "DORMAND",
      "EMERIND",
      "GOOCAND",
      "WAUDAND",
      "WILPFDD"
    ),
    start_year = c(2005, 2018, 1993, 2000, 2006, 2007, 2003, 2013)
  )

  data_plot <- data_year_median |>
    dplyr::left_join(lake_start_years, by = "STATIONID") |>
    dplyr::filter(is.na(start_year) | year >= start_year)

  ## RETURN --------------------------------------------------------------------

  return(list(
    data_long = data_long,
    data_wide = data_wide,
    data_monthly = data_monthly,
    data_current_year_points = data_current_year_points,
    data_year_median = data_year_median,
    data_plot = data_plot
  ))
}
