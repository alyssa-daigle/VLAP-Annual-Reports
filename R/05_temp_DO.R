make_temp_DO <- function(INPUT_PATH, OUTPUT_PATH) {
  # -----------------------------
  # Load data (YEAR-driven file)
  # -----------------------------
  do_file <- file.path(
    INPUT_PATH,
    paste0("vlap-profiles-", YEAR, ".csv")
  )

  data <- read.csv(do_file)

  # -----------------------------
  # Output directory
  # -----------------------------
  if (!dir.exists(OUTPUT_PATH)) {
    dir.create(OUTPUT_PATH, recursive = TRUE)
  }

  # -----------------------------
  # Clean and prepare
  # -----------------------------
  data_wide <- data %>%
    filter(ACTTYPE != "QUALITY CONTROL FIELD DUPLICATE MSR/OBS") |>
    select(
      ACTIVITYID,
      STATIONID,
      STARTDATE,
      DEPTH,
      WSHEDPARMNAME,
      NUMRESULT
    ) %>%
    mutate(
      WSHEDPARMNAME = recode(
        WSHEDPARMNAME,
        "TEMPERATURE WATER" = "TEMP_WATER",
        "DISSOLVED OXYGEN" = "DISSOLVED_OXYGEN",
        "DISSOLVED OXYGEN SATURATION" = "DO_SATURATION"
      )
    ) %>%
    pivot_wider(
      id_cols = c(ACTIVITYID, STATIONID, STARTDATE, DEPTH),
      names_from = WSHEDPARMNAME,
      values_from = NUMRESULT,
      values_fn = ~ {
        vals <- unique(.x)
        if (length(vals) == 1) vals else NA_real_
      }
    ) %>%
    rename(DATE = STARTDATE) %>%
    select(
      ACTIVITYID,
      STATIONID,
      DATE,
      DEPTH,
      TEMP_WATER,
      DISSOLVED_OXYGEN,
      DO_SATURATION
    )

  # -----------------------------
  # Prepare temperature and DO data
  # -----------------------------
  temp_do <- data_wide |>
    transmute(
      ACTIVITYID,
      Station = STATIONID,
      Date = as.Date(DATE, format = "%d-%b-%y"),
      Depth = as.numeric(DEPTH),
      Temp = as.numeric(TEMP_WATER),
      DO = as.numeric(DISSOLVED_OXYGEN)
    ) |>
    mutate(
      Month = factor(
        format(Date, "%B"),
        levels = month.name,
        ordered = TRUE
      )
    ) |>
    filter(!is.na(Station)) |>
    filter(Month %in% c("May", "June", "July", "August", "September"))

  stations <- sort(unique(temp_do$Station))

  lapply(stations, function(stn) {
    message(paste0("Working on temp_DO for ", stn, "\n"))

    temp_do_stn <- temp_do |> filter(Station == stn)

    # -----------------------------
    # Average duplicate profiles
    # -----------------------------
    temp_do_avg <- temp_do_stn |>
      group_by(Date, Depth) |>
      summarise(
        Temp = mean(Temp, na.rm = TRUE),
        DO = mean(DO, na.rm = TRUE),
        Month = first(Month),
        .groups = "drop"
      )

    max_depth <- max(temp_do_avg$Depth, na.rm = TRUE)
    months_present <- sort(unique(temp_do_avg$Month))
    n_months <- length(months_present)

    # Shapes (for months)
    shape_values <- c(21, 22, 23, 24, 25)[seq_len(n_months)]

    # --- Automatic x-axis limits ---
    temp_range <- range(temp_do_avg$Temp, na.rm = TRUE)

    temp_limits <- if (diff(temp_range) < 1) {
      # nearly isothermal
      c(floor(temp_range[1] - 1), ceiling(temp_range[2] + 1))
    } else {
      temp_range
    }

    DO_range <- range(temp_do_avg$DO, na.rm = TRUE)

    DO_limits <- if (diff(DO_range) < 1) {
      # nearly uniform DO
      c(floor(DO_range[1] - 1), ceiling(DO_range[2] + 1))
    } else {
      DO_range
    }

    # -----------------------------
    # Temperature plot
    # -----------------------------
    p_temp <- ggplot(
      temp_do_avg,
      aes(x = Temp, y = Depth, group = Date, shape = Month, color = Month)
    ) +
      geom_path(aes(color = Month), linewidth = 0.5) +
      geom_point(aes(fill = Month), size = 2.2, stroke = 0.6) +
      scale_color_manual(
        values = scales::seq_gradient_pal("#49A751", "#0B4F1A")(seq(
          0,
          1,
          length.out = n_months
        ))
      ) +
      scale_fill_manual(
        values = scales::seq_gradient_pal("#49A751", "#0B4F1A")(seq(
          0,
          1,
          length.out = n_months
        ))
      ) +
      scale_shape_manual(
        values = shape_values,
        guide = guide_legend(
          override.aes = list(color = "black", fill = "black")
        )
      ) +
      scale_y_reverse(
        limits = c(max_depth, 0),
        breaks = seq(0, ceiling(max_depth), by = 1)
      ) +
      scale_x_continuous(limits = temp_limits) +
      labs(x = "Temperature (°C)", y = "Depth (m)") +
      theme_bw(base_size = 13) +
      theme_temp_DO() +
      theme(
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size = 10),
        panel.grid.minor = element_blank(),
        legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
        legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0),
        axis.title.x = element_text(margin = margin(t = 2)),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9)
      )

    # -----------------------------
    # DO plot
    # -----------------------------
    p_DO <- ggplot(
      temp_do_avg,
      aes(x = DO, y = Depth, group = Date, shape = Month, color = Month)
    ) +
      geom_path(aes(color = Month), linewidth = 0.5) +
      geom_point(aes(fill = Month), size = 2.2, stroke = 0.6) +
      scale_color_manual(
        values = scales::seq_gradient_pal("#579AC7", "#0B2E6B")(seq(
          0,
          1,
          length.out = n_months
        ))
      ) +
      scale_fill_manual(
        values = scales::seq_gradient_pal("#579AC7", "#0B2E6B")(seq(
          0,
          1,
          length.out = n_months
        ))
      ) +
      scale_shape_manual(
        values = shape_values,
        guide = guide_legend(
          override.aes = list(color = "black", fill = "black")
        )
      ) +
      scale_y_reverse(
        limits = c(max_depth, 0),
        breaks = seq(0, ceiling(max_depth), by = 1)
      ) +
      scale_x_continuous(limits = DO_limits) +
      labs(x = "Dissolved Oxygen (mg/L)", y = "") +
      theme_bw(base_size = 13) +
      theme_temp_DO() +
      theme(
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size = 8),
        panel.grid.minor = element_blank(),
        legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
        legend.box.margin = margin(t = 0, r = 0, b = 0, l = 0),
        axis.title.x = element_text(margin = margin(t = 2)),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9)
      )

    # -----------------------------
    # Extract shared legend
    # -----------------------------
    legend <- cowplot::get_legend(p_temp)

    # Remove legends from individual plots
    p_temp_noleg <- p_temp + theme(legend.position = "none")
    p_DO_noleg <- p_DO + theme(legend.position = "none")

    # -----------------------------
    # Combine plots side-by-side
    # -----------------------------
    combined_panels <- plot_grid(
      p_temp_noleg,
      p_DO_noleg,
      ncol = 2,
      align = "h",
      rel_widths = c(1, 1)
    )

    # -----------------------------
    # Add shared title + legend
    # -----------------------------
    combined_final <- plot_grid(
      ggdraw() +
        draw_label(
          paste0("Temperature and Dissolved Oxygen Profiles (", YEAR, ")"),
          fontface = "bold",
          fontfamily = "Calibri",
          size = 13,
          x = 0.5,
          hjust = 0.5
        ),

      plot_grid(
        combined_panels,
        ggdraw(),
        ncol = 2,
        rel_widths = c(1, 0.02)
      ),

      ggdraw() +
        draw_label(
          "Month of Profile",
          fontface = "bold",
          size = 10,
          x = 0.5,
          hjust = 0.5,
          y = 0.5
        ),

      legend,
      ncol = 1,
      rel_heights = c(0.12, 1, 0.10)
    )

    # -----------------------------
    # Output filenames
    # -----------------------------
    filename <- paste0(stn, "_profile.png")

    output_file <- file.path(
      OUTPUT_PATH,
      filename
    )

    temp_file <- tempfile(
      pattern = "temp_DO_",
      tmpdir = OUTPUT_PATH,
      fileext = ".png"
    )

    border_file <- tempfile(
      pattern = "temp_DO_border_",
      tmpdir = OUTPUT_PATH,
      fileext = ".png"
    )

    # -----------------------------
    # Save plot to temporary file
    # -----------------------------
    ggsave(
      filename = temp_file,
      plot = combined_final,
      width = 8,
      height = 4,
      dpi = 300,
      bg = "white"
    )

    # -----------------------------
    # Add border to separate file
    # -----------------------------
    img <- magick::image_read(temp_file)

    img_bordered <- magick::image_border(
      img,
      color = "black",
      geometry = "7x7"
    )

    magick::image_write(
      img_bordered,
      path = border_file,
      format = "png"
    )

    # -----------------------------
    # Copy bordered image to final output
    # -----------------------------
    if (file.exists(output_file)) {
      file.remove(output_file)
    }

    file.copy(
      from = border_file,
      to = output_file,
      overwrite = TRUE
    )

    # -----------------------------
    # Clean up temporary files
    # -----------------------------
    unlink(
      c(
        temp_file,
        border_file
      )
    )
  })
}
