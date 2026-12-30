report_gen <- function() {
  # Load .env if present (optional legacy support)
  if (file.exists(".env")) {
    if (!requireNamespace("dotenv", quietly = TRUE)) {
      install.packages("dotenv")
    }
    library(dotenv)
    load_dot_env(".env")
  }

  # ---- sanity checks ----
  if (!dir.exists(INPUT_PATH)) {
    stop("Input path does not exist: ", INPUT_PATH)
  }

  if (!dir.exists(TEMPLATE_PATH)) {
    stop("Template path does not exist: ", TEMPLATE_PATH)
  }

  if (!dir.exists(REPORT_PATH)) {
    dir.create(REPORT_PATH, recursive = TRUE)
  }

  # ---- completion tracking ----
  COMPLETED_PATH <- file.path(REPORT_PATH, "completed")

  if (!dir.exists(COMPLETED_PATH)) {
    dir.create(COMPLETED_PATH, recursive = TRUE)
  }

  # ---- load lake map (YEAR-agnostic static lookup file) ----
  LAKEMAP <- read.csv(file.path(INPUT_PATH, "LAKEMAP_final.csv"))

  lake_reports <- CYA_updated |>
    distinct(RELLAKE, TOWN)

  for (i in seq_len(nrow(lake_reports))) {
    lake <- lake_reports$RELLAKE[i]
    town <- lake_reports$TOWN[i]

    message(
      "\nGenerating report ",
      i,
      " of ",
      nrow(lake_reports),
      ": ",
      lake,
      " - ",
      town
    )

    # ---- stations ----
    stations <- CYA_updated |>
      filter(RELLAKE == lake, TOWN == town) |>
      pull(STATIONID) |>
      unique()

    # ---- PUB lookup ----
    pub_val <- LAKEMAP |>
      filter(STATIONID %in% stations) |>
      pull(PUB) |>
      unique() |>
      na.omit()

    if (length(pub_val) > 1) {
      stop(
        "Multiple PUB values found for ",
        lake,
        " - ",
        town,
        ": ",
        paste(pub_val, collapse = ", ")
      )
    }

    pub_val <- if (length(pub_val) == 0) {
      NA_character_
    } else {
      as.character(pub_val[[1]])
    }

    # ---- output file ----
    output_file <- file.path(
      REPORT_PATH,
      paste0(
        YEAR,
        "-",
        tolower(gsub(" ", "-", lake)),
        "-",
        tolower(gsub(" ", "-", town)),
        ".docx"
      )
    )

    # ---- completion check ----
    completion_file <- file.path(
      COMPLETED_PATH,
      basename(output_file)
    )

    if (file.exists(completion_file)) {
      message("Skipping completed report: ", basename(output_file))
      next
    }

    # ---- render Rmd ----
    rmarkdown::render(
      input = file.path(TEMPLATE_PATH, "concept_template.Rmd"),
      output_file = output_file,
      params = list(
        lake = lake,
        town = town,
        stations = stations,
        TABLE_PATH = TABLE_PATH,
        pub = pub_val,
        year = YEAR
      ),
      envir = new.env()
    )

    # ---- post-process Word doc ----
    doc <- officer::read_docx(output_file)

    doc <- officer::headers_replace_all_text(
      doc,
      old_value = "<<pub>>",
      new_value = ifelse(is.na(pub_val), "", pub_val),
      only_at_cursor = FALSE
    )

    # ---- tags ----
    tags <- c(
      "vlap",
      "report",
      YEAR,
      "Watershed Management",
      "vlapreport",
      lake,
      town
    )

    doc <- officer::set_doc_properties(
      doc,
      title = paste(
        str_to_title(lake),
        str_to_title(town),
        YEAR,
        "VLAP Report"
      ),
      subject = paste(tags, collapse = ", "),
      keywords = paste(tags, collapse = ", ")
    )

    # ---- write finalized document locally ----
    temp_output <- tempfile(
      pattern = "vlap_report_",
      fileext = ".docx"
    )

    print(
      doc,
      target = temp_output
    )

    # Verify temporary document
    if (
      !file.exists(temp_output) ||
        file.info(temp_output)$size == 0
    ) {
      stop("Failed to create finalized report: ", lake, " - ", town)
    }

    # ---- copy finalized document to network drive ----
    copied <- FALSE

    for (attempt in seq_len(5)) {
      copied <- file.copy(
        from = temp_output,
        to = output_file,
        overwrite = TRUE
      )

      if (copied) {
        break
      }

      Sys.sleep(2)
    }

    unlink(temp_output)

    if (!copied) {
      stop(
        "Could not copy finalized report to network drive: ",
        output_file
      )
    }

    # ---- mark report as completed ----
    marker_created <- file.create(completion_file)

    if (!marker_created) {
      stop(
        "Report generated, but completion marker could not be created: ",
        completion_file
      )
    }

    message("Successfully completed: ", basename(output_file))
  }

  message("\nAll reports generated or already completed in: ", REPORT_PATH)
}
