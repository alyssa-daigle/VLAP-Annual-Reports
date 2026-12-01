make_chl_tp_secchi <- function(data_plot, INPUT_PATH, OUTPUT_PATH) {
  # Override OUTPUT_PATH if not explicitly provided
  if (missing(OUTPUT_PATH) || is.null(OUTPUT_PATH)) {
    OUTPUT_PATH <- file.path(OUTPUT_BASE, "chl_tp_secchi")
  }

  dir.create(OUTPUT_PATH, recursive = TRUE, showWarnings = FALSE)

  # Get list of unique stations to process
  station_list <- data_plot |>
    filter(grepl("DEEP", STATNAM, ignore.case = TRUE)) |>
    distinct(STATIONID) |>
    pull(STATIONID)

  # Loop through each station independently
  for (station_id in station_list) {
    message("Processing station: ", station_id)

    # Determine which Secchi variable to use
    secchi_var <- if (
      startsWith(station_id, "SUNSUN") |
        startsWith(station_id, "NUBNELD")
    ) {
      "SECCHI"
    } else {
      "SECCHI_NVS"
    }

    # Subset data to current station
    df_plot <- data_plot |>
      filter(STATIONID == station_id) |>
      filter(
        !is.na(CHL_comp) | !is.na(TP_epi) | !is.na(.data[[secchi_var]])
      ) |>
      arrange(year)

    # Count distinct years with actual sampling data
    n_years_data <- dplyr::n_distinct(df_plot$year[!is.na(df_plot$year)])

    # Skip station if no data, missing current year, or fewer than 2 years of data
    if (
      nrow(df_plot) == 0 ||
        !any(df_plot$year == YEAR) ||
        n_years_data < 2
    ) {
      warning(
        "Skipping ",
        station_id,
        ": insufficient data (",
        n_years_data,
        " year(s) of data, current year = ",
        YEAR,
        ")"
      )
      next
    }

    # Generate continuous sequence of years
    all_years <- min(df_plot$year):max(df_plot$year)

    fill_list <- list(
      TP_epi = NA,
      CHL_comp = NA
    )
    fill_list[[secchi_var]] <- NA

    df_plot <- df_plot |>
      complete(
        year = all_years,
        fill = fill_list
      ) |>
      mutate(year = as.numeric(year)) |>
      arrange(year)

    # Define y-axis limits
    y_max_left <- max(c(df_plot$TP_epi, df_plot$CHL_comp), na.rm = TRUE) * 1.5
    y_max_right <- max(df_plot[[secchi_var]], na.rm = TRUE) * 1.5

    if (!is.finite(y_max_left) || !is.finite(y_max_right)) {
      warning(
        "Skipping station ",
        station_id,
        ": no finite values for plotting"
      )
      next
    }

    # Mann Kendall
    mk_file <- file.path(
      MK_PATH,
      paste0("MannKendall_", station_id, ".csv")
    )

    has_MK <- file.exists(mk_file)
    MK_table <- if (has_MK) read.csv(mk_file) else NULL

    # Final output path
    output_file <- file.path(
      OUTPUT_PATH,
      paste0(station_id, "_chl_tp_secchi.png")
    )

    # Temporary filenames
    temp_file <- tempfile(
      pattern = "chl_tp_secchi_",
      tmpdir = OUTPUT_PATH,
      fileext = ".png"
    )

    border_file <- tempfile(
      pattern = "chl_tp_secchi_border_",
      tmpdir = OUTPUT_PATH,
      fileext = ".png"
    )

    # Begin plotting
    png(temp_file, width = 8, height = 4, units = "in", res = 200)
    par(family = "Calibri", mar = c(3.8, 4, 4.2, 3.8))

    n_years <- length(unique(df_plot$year))
    x_min <- min(df_plot$year)
    x_max <- max(df_plot$year)

    # Empty left-axis plot
    plot(
      df_plot$year,
      df_plot$TP_epi,
      type = "n",
      xlim = c(x_min, x_max),
      ylim = c(0, y_max_left),
      xlab = "",
      ylab = "",
      main = "",
      axes = FALSE,
      yaxs = "i"
    )
    box()
    title(
      main = "Historical Chlorophyll-a, Epilimnetic Phosphorus, and Transparency Data",
      line = 2.5,
      cex.main = 1.05
    )
    axis(
      side = 2,
      at = seq(0, ceiling(y_max_left / 5) * 5, by = 5),
      font.axis = 2,
      las = 1,
      cex.axis = 0.75
    )
    mtext(
      "Chlorophyll-a & Total Phosphorus (µg/L)",
      side = 2,
      line = 2.5,
      cex = 0.85,
      font = 2
    )

    axis(side = 1, at = df_plot$year, labels = FALSE)
    y_pos <- par("usr")[3] - 0.06 * diff(par("usr")[3:4])
    text(
      x = df_plot$year + 0.15,
      y = y_pos,
      labels = df_plot$year,
      srt = 45,
      adj = 1,
      xpd = TRUE,
      font = 2,
      cex = 0.65
    )
    mtext("Year", side = 1, line = 2, cex = 0.85, font = 2)

    # Secchi overlay
    par(new = TRUE)
    plot(
      df_plot$year,
      df_plot[[secchi_var]],
      type = "n",
      axes = FALSE,
      xlab = "",
      ylab = "",
      ylim = c(y_max_right, 0),
      yaxs = "i"
    )

    bar_width <- if (n_years < 10) 0.18 else 0.28
    with(
      df_plot,
      rect(
        year - bar_width,
        0,
        year + bar_width,
        df_plot[[secchi_var]],
        col = adjustcolor("lightsteelblue2", alpha.f = 0.5),
        border = "gray20"
      )
    )

    axis(
      side = 4,
      at = seq(0, ceiling(y_max_right), by = 1),
      labels = seq(0, ceiling(y_max_right), by = 1),
      font.axis = 2,
      cex.axis = 0.75,
      las = 2
    )
    mtext(
      "Transparency (m)",
      side = 4,
      line = 1.8,
      cex = 0.85,
      font = 2,
      las = 3
    )

    # TP and CHL overlay
    par(new = TRUE)
    plot(
      df_plot$year,
      df_plot$TP_epi,
      type = "o",
      pch = 17,
      col = "red4",
      cex = 1.0,
      axes = FALSE,
      xlab = "",
      ylab = "",
      ylim = c(0, y_max_left),
      yaxs = "i",
      lwd = 1.75
    )
    lines(
      df_plot$year,
      df_plot$CHL_comp,
      type = "o",
      pch = 16,
      col = "green4",
      cex = 1.0,
      lwd = 1.75
    )

    # Mann Kendall trend lines (if any)
    if (has_MK) {
      add_mk_line <- function(var, col, lty) {
        slope <- MK_table |>
          filter(Parameter == var) |>
          pull(sen_slope) |>
          na.omit()

        if (length(slope) != 1) {
          return(NULL)
        }
        slope <- slope[1]

        df_var <- df_plot |> filter(!is.na(.data[[var]]))
        if (nrow(df_var) < 2) {
          return(NULL)
        }

        x_vals <- range(df_var$year, na.rm = TRUE)

        intercept <- mean(df_var[[var]], na.rm = TRUE) -
          slope * mean(df_var$year, na.rm = TRUE)

        y_vals <- intercept + slope * x_vals

        lines(
          x_vals,
          y_vals,
          col = col,
          lty = lty,
          lwd = 1.75
        )
      }

      add_mk_line("TP_epi", "red4", lty = 2)
      add_mk_line("CHL_comp", "green4", lty = 3)

      scale_secchi_to_left <- function(y) {
        (y / y_max_right) * y_max_left
      }

      add_mk_line_secchi <- function(var, col, lty) {
        slope <- MK_table |>
          filter(Parameter == var) |>
          pull(sen_slope) |>
          na.omit()

        if (length(slope) != 1) {
          return(NULL)
        }
        slope <- slope[1]

        df_var <- df_plot |> filter(!is.na(.data[[var]]))
        if (nrow(df_var) < 2) {
          return(NULL)
        }

        x_vals <- range(df_var$year, na.rm = TRUE)

        intercept <- mean(df_var[[var]], na.rm = TRUE) -
          slope * mean(df_var$year, na.rm = TRUE)

        y_vals <- intercept + slope * x_vals

        # Scale to left axis
        y_vals_inverted <- y_max_right - y_vals
        y_vals_scaled <- scale_secchi_to_left(y_vals_inverted)

        lines(
          x_vals,
          y_vals_scaled,
          col = col,
          lty = lty,
          lwd = 1.75
        )
      }

      add_mk_line_secchi(secchi_var, "blue4", lty = 4)
    }

    # Legends (unchanged)
    par(xpd = NA)
    legend(
      x = "top",
      inset = -0.18,
      legend = c(
        "Transparency (m)",
        "Chlorophyll-a (µg/L)",
        "Total Phosphorus (µg/L)"
      ),
      pch = c(22, 16, 17),
      pt.bg = c("lightsteelblue2", NA, NA),
      col = c("black", "springgreen4", "red4"),
      lty = c(0, 1, 1),
      lwd = c(1, 1.1, 1.1),
      pt.cex = c(1.25, 0.8, 0.8),
      bty = "n",
      ncol = 3,
      cex = 0.65,
      text.font = 2
    )

    # Trend legend (unchanged except secchi_var)
    trend_items <- c()
    col_items <- c()
    lty_items <- c()
    lwd_items <- c()

    if (has_MK) {
      slope_sec <- MK_table |>
        filter(Parameter == secchi_var) |>
        pull(sen_slope)

      if (length(slope_sec) > 0 && !is.na(slope_sec)) {
        trend_items <- c(trend_items, "Transparency Trend")
        col_items <- c(col_items, "blue4")
        lty_items <- c(lty_items, 4)
        lty_items <- c(lty_items, 3)
        lty_items <- c(lty_items, 2)
        lwd_items <- c(lwd_items, 1.75)
      }

      slope_chl <- MK_table |>
        filter(Parameter == "CHL_comp") |>
        pull(sen_slope)

      if (length(slope_chl) > 0 && !is.na(slope_chl)) {
        trend_items <- c(trend_items, "Chlorophyll-a Trend")
        col_items <- c(col_items, "green4")
        lty_items <- c(lty_items, 2)
        lwd_items <- c(lwd_items, 1.75)
      }

      slope_tp <- MK_table |>
        filter(Parameter == "TP_epi") |>
        pull(sen_slope)

      if (length(slope_tp) > 0 && !is.na(slope_tp)) {
        trend_items <- c(trend_items, "Total Phosphorus Trend")
        col_items <- c(col_items, "red4")
        lty_items <- c(lty_items, 2)
        lwd_items <- c(lwd_items, 1.75)
      }
    }

    if (length(trend_items) > 0) {
      legend(
        x = "top",
        inset = c(-0.18, -0.12),
        legend = trend_items,
        col = col_items,
        lty = lty_items,
        lwd = lwd_items,
        bty = "n",
        ncol = 3,
        cex = 0.65,
        text.font = 2
      )
    }

    dev.off()

    # Add black border using a separate temporary file
    img <- magick::image_read(temp_file)

    img_bordered <- magick::image_border(
      img,
      color = "black",
      geometry = "3.5x3.5"
    )

    magick::image_write(
      img_bordered,
      path = border_file,
      format = "png"
    )

    # Replace original output with finished image
    if (file.exists(output_file)) {
      file.remove(output_file)
    }

    file.copy(
      from = border_file,
      to = output_file,
      overwrite = TRUE
    )

    # Clean up temporary files
    unlink(c(temp_file, border_file))

    message(" -> Saved: ", basename(output_file))
  }

  message("All plots saved to: ", OUTPUT_PATH)
}
