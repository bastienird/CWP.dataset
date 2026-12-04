#' Summarising_step
#'
#' This function performs various summarizing steps on data related to species and gear types, retrieving data from a database,
#' processing it, and rendering output reports.
#'
#' @param main_dir Character. The main directory containing the entities. (jobs/entities)
#' @param connectionDB Object. The database connection.
#' @param config List. Configuration list containing metadata and options for processing.
#' @param source_authoritylist Vector. Vector of source_authority to filter on, "all" being all of them.
#' @param savestep No longer used: the result of each analysis is always saved (.rds), in the
#'   directory of the entity. Kept so that existing calls do not fail.
#' @param nameoutput Character, name of the output directory of the report
#' @param usesave Logical Should the results saved by a previous run be used instead of rerunning everything ?
#' @param sizepdf Character string. La taille peut prendre les valeurs suivantes :
#'   \itemize{
#'     \item `"long"` (par défaut) : Long with coverage.
#'     \item `"middle"` : Long without coverage
#'     \item `"short"` : Only first characteristics, first differences and main table of steps
#'   }
#' @param parameter_colnames_to_keep_fact Vector: what column to display
#' @return NULL. The function has side effects, such as writing files and rendering reports.
#' @param render_pdf Logical. Should the PDF report be rendered in addition to the HTML one?
#'   Default `FALSE`: only the HTML report is produced, which needs no LaTeX installation. With
#'   `TRUE`, the PDF is rendered if `lualatex` is available (for instance through TinyTeX);
#'   otherwise a warning is logged and only the HTML report is produced.
#' @param interactive Logical. Should the HTML report use the interactive version of the plots
#'   that have one (maps, with the {leaflet} package)? Default `TRUE`. The PDF report always uses
#'   the static plots. Without {leaflet}, the static maps are used.
#' @param fast_and_heavy No longer supported, kept so that existing calls do not fail: each
#'   result is saved to its own .rds file and read back by the chapter that needs it, which uses
#'   less memory than keeping them all in the environment of the report (`TRUE` gives a warning
#'   and is ignored).
#'
#' @examples
#' \dontrun{
#' connectionDB <- DBI::dbConnect(RSQLite::SQLite(), ":memory:") # Connexion temporaire
#' config <- list() # Simule une configuration
#' summarising_step(main_dir = "chemin/vers/dossier", connectionDB, config)
#' }
#' @import dplyr
#' @import sf
#' @importFrom futile.logger flog.info flog.warn flog.error
#' @export
summarising_step <- function(main_dir, connectionDB, config, source_authoritylist = c("all", "IOTC", "WCPFC", "IATTC", "ICCAT", "CCSBT"), sizepdf = "long",
                             savestep = FALSE, nameoutput = NULL, usesave = FALSE, fast_and_heavy = FALSE, parameter_colnames_to_keep_fact = NULL,
                             render_pdf = FALSE, interactive = TRUE) {
  if (isTRUE(fast_and_heavy)) {
    futile.logger::flog.warn(
      "fast_and_heavy = TRUE is no longer supported: the analyses are saved to files and the report reads them back."
    )
  }

  if (sizepdf == "long") {
    coverage <- TRUE
  } else if (sizepdf %in% c("middle", "short")) {
    coverage <- FALSE
  } else {
    stop('Please provide a correct sizepdf, "short", "middle" or "long"')
  }

  old_options <- options(CWP.dataset.interactive = isTRUE(interactive))
  on.exit(options(old_options), add = TRUE)

  # The HTML report only needs pandoc and is always rendered. The PDF needs a
  # LaTeX installation: it is rendered only when asked for and when the engine
  # of the report (lualatex, see inst/rmd/index.Rmd) is available.
  pdf_render_available <- FALSE
  if (isTRUE(render_pdf)) {
    pdf_render_available <- nzchar(Sys.which("lualatex"))
    if (!pdf_render_available) {
      futile.logger::flog.warn(
        "PDF demande mais lualatex introuvable (TinyTeX non installe ?) : seul le HTML/gitbook sera genere."
      )
    }
  }

  futile.logger::flog.info(paste0("Size pdf is:", sizepdf))

  ancient_wd <- getwd()
  # Folder served by the explorer the reports link to (see cwp_explorer_service())
  # (relative paths are resolved like the entity directories, from here::here())
  explorer_root <- getOption("CWP.dataset.explorer_root", main_dir)
  if (!fs::is_absolute_path(explorer_root)) explorer_root <- here::here(explorer_root)
  explorer_root <- as.character(fs::path_abs(explorer_root))
  futile.logger::flog.info("Starting Summarising_step function")

  entity_dirs <- list.dirs(file.path(main_dir, "entities"), full.names = TRUE, recursive = FALSE)
  # entity_dirs <- entity_dirs[2]

  i <- 1
  futile.logger::flog.info("Sourced all required functions")
  cwp_grid_file <- system.file("extdata", "cl_areal_grid.csv", package = "CWP.dataset")
  if (!file.exists(cwp_grid_file)) {
    stop("cl_areal_grid.csv not found in inst/extdata - run data-raw/download_codelists.R")
  }
  shp_raw <- sf::st_read(cwp_grid_file, show_col_types = FALSE)
  shapefile.fix <- sf::st_as_sf(shp_raw, wkt = "geom_wkt", crs = 4326)
  shapefile.fix <- dplyr::rename(shapefile.fix,
    cwp_code = CWP_CODE,
    geom     = geom_wkt
  )
  futile.logger::flog.info("New function")

  continent <- cwp_default_continent()

  if (is.null(continent)) {
    futile.logger::flog.warn("Continent data not found in the database. Fetching from WFS service.")

    url <- "https://www.fao.org/fishery/geoserver/wfs"

    serviceVersion <- "1.0.0"

    logger <- "INFO"

    WFS <- WFSClient$new(url = "https://www.fao.org/fishery/geoserver/fifao/wfs", serviceVersion = "1.0.0", logger = "INFO")

    continent <- WFS$getFeatures("fifao:UN_CONTINENT2")

    futile.logger::flog.info("Fetched continent data from WFS service")
  }

  for (entity_dir in entity_dirs) {
    futile.logger::flog.info("Processing entity directory: %s", entity_dir)

    # Match the entity on its identifier rather than on its position: the
    # alphabetical order of the directories is not necessarily the config order.
    entities <- config$metadata$content$entities
    entity_ids <- vapply(entities, function(e) {
      id <- tryCatch(as.character(e$identifiers[["id"]]), error = function(err) NA_character_)
      if (length(id) == 1) id else NA_character_
    }, character(1))
    entity_index <- match(basename(entity_dir), entity_ids)
    if (is.na(entity_index)) {
      futile.logger::flog.warn(
        "No entity with id '%s' in config, falling back to position %s",
        basename(entity_dir), i
      )
      entity_index <- i
    }
    entity <- entities[[entity_index]]
    i <- i + 1
    action <- entity$data$actions[[1]]
    opts <- action$options

    if (is.null(parameter_colnames_to_keep_fact)) {
      if (opts$fact == "effort") {
        futile.logger::flog.warn("Effort dataset not displayed for now")
        parameter_colnames_to_keep_fact <- c(
          "source_authority", "fishing_mode_label", "geographic_identifier", "fishing_fleet_label", "gear_type_label",
          "measurement_unit", "measurement_value", "gridtype", "species_group", "species_label", "measurement_type"
        )
      } else {
        parameter_colnames_to_keep_fact <- c(
          "source_authority", "fishing_fleet_label",
          "fishing_mode_label", "geographic_identifier",
          "measurement_unit", "measurement_value", "gridtype",
          "species_label", "gear_type_label"
        )
      }
    }
    entity_name <- basename(entity_dir)
    setwd(here::here(entity_dir))
    # copy_project_files(original_repo_path = here::here("Analysis_markdown"), new_repo_path = getwd())

    step_dirs <- cwp_list_step_dirs("Markdown")
    futile.logger::flog.info("Listed %s step directories", length(step_dirs))

    for (step_dir in step_dirs) {
      `%notin%` <- Negate(`%in%`)
      # An "ancient" copy means the dataset of this step is already enriched
      if (length(list.files(step_dir, pattern = "^ancient\\.(parquet|rds|qs)$")) == 0) {
        file <- cwp_step_data_path(step_dir)
        data <- read_data(file)
        # copy.date keeps the original date, which gives the order of the steps
        file.copy(
          from = file, to = file.path(step_dir, paste0("ancient.", tools::file_ext(file))),
          copy.date = TRUE
        )
        data <- CWP.dataset::enrich_dataset_if_needed(data, shp_raw = shp_raw, with_geom = FALSE)$without_geom
        data <- data %>% dplyr::mutate(measurement_unit = dplyr::case_when(
          measurement_unit %in% c("MT", "t", "MTNO", "Tons") ~ "Tons",
          measurement_unit %in% c("NO", "NOMT", "no", "Number of fish") ~ "Number of fish", TRUE ~ as.character(measurement_unit)
        ))

        cwp_write_step_data(data, step_dir)
        rm(data)
        futile.logger::flog.info("Processed and saved data for step: %s", step_dir)
      } else {
        futile.logger::flog.info("Retrieving processed data: %s", step_dir)
      }
    }
    # Path of the dataset of each step, in processing order
    sub_list_dir_2 <- vapply(step_dirs, cwp_step_data_path, character(1), USE.NAMES = FALSE)
    parameter_resolution_filter <- opts$resolution_filter
    parameter_filtering <- opts$parameter_filtering
    for (s in seq_along(source_authoritylist)) {
      if (source_authoritylist[s] == "all") {
        parameter_filtering <- opts$parameter_filtering
      } else {
        parameter_filtering$source_authority <- source_authoritylist[s]
      }

      prefix <- paste0(sizepdf, source_authoritylist[s])

      # Script to explore the steps of this report with filters (see cwp_explore())
      explorer_script <- tryCatch(
        {
          explorer_file <- if (source_authoritylist[s] == "all") {
            "explorer.R"
          } else {
            paste0("explorer_", source_authoritylist[s], ".R")
          }
          cwp_write_explorer_script(step_dirs, explorer_file,
            selected = parameter_filtering,
            title = entity$identifiers[["id"]]
          )
          as.character(fs::path_abs(explorer_file))
        },
        error = function(e) {
          futile.logger::flog.warn("Explorer script not written: %s", conditionMessage(e))
          NULL
        }
      )

      # Link of the report to the explorer, kept in a file: the variables of the
      # report that look like paths are rewritten (see build_book())
      explorer_info <- tryCatch(
        {
          explore_steps <- unique(step_dirs[c(1, length(step_dirs))])
          info_file <- sub("\\.R$", ".rds", explorer_file)
          cwp_save_object(list(
            url = cwp_explorer_link(explore_steps, explorer_root, selected = parameter_filtering),
            base_url = cwp_explorer_base_url(),
            root = explorer_root,
            script = if (is.null(explorer_script)) NULL else basename(explorer_script)
          ), info_file)
          as.character(fs::path_abs(info_file))
        },
        error = function(e) {
          futile.logger::flog.warn("Link to the explorer not written: %s", conditionMessage(e))
          NULL
        }
      )

      parameters_child_global <- list(
        fig.path = paste0("tableau_recap_global_action/figures/"),
        parameter_filtering = parameter_filtering,
        parameter_resolution_filter = parameter_resolution_filter
      )

      # Each analysis is saved in its own file and the report reads it back
      # when it needs it (see build_book()): only one analysis is in memory at
      # a time. With usesave = TRUE, the files of a previous run are used
      # instead of running the analyses again.
      path_to_qs_final <- paste0(prefix, "path_to_qs_final.rds")
      path_to_qs_summary <- paste0(prefix, "path_to_qs_summary.rds")
      path_to_process_fisheries_data_list <- paste0(prefix, "process_fisheries_data_list.rds")

      if (usesave && file.exists(path_to_qs_final)) {
        futile.logger::flog.info("Using saved data for %s", path_to_qs_final)
      } else {
        child_env_last_result <- CWP.dataset::comprehensive_cwp_dataframe_analysis(
          parameter_init = sub_list_dir_2[length(sub_list_dir_2)],
          parameter_final = NULL,
          fig.path = parameters_child_global$fig.path,
          parameter_fact = opts$fact,
          parameter_colnames_to_keep = parameter_colnames_to_keep_fact,
          coverage = TRUE,
          shapefile_fix = shapefile.fix,
          continent = continent,
          parameter_resolution_filter = parameters_child_global$parameter_resolution_filter,
          parameter_filtering = parameters_child_global$parameter_filtering,
          parameter_titre_dataset_1 = entity$identifiers[["id"]],
          parameter_geographical_dimension_groupping = "gridtype",
          unique_analyse = TRUE
        )

        filename <- paste0("Report_on_", entity$identifiers[["id"]])
        new_path <- file.path(parameters_child_global$fig.path, filename)
        dir.create(new_path, recursive = TRUE)
        child_env_last_result$fig.path <- new_path
        child_env_last_result$step_title_t_f <- FALSE
        child_env_last_result$child_header <- "#"
        child_env_last_result$parameter_titre_dataset_1 <- entity$identifiers[["id"]]
        cwp_save_object(child_env_last_result, path_to_qs_final)
        rm(child_env_last_result)
        gc()
      }

      if (usesave && file.exists(path_to_qs_summary)) {
        futile.logger::flog.info("Using saved data for %s", path_to_qs_summary)
        new_path <- file.path(parameters_child_global$fig.path, paste0("/Comparison/initfinal_", basename(sub_list_dir_2[1]), "_", basename(sub_list_dir_2[length(sub_list_dir_2)])))
      } else {
        child_env_first_to_last_result <- CWP.dataset::comprehensive_cwp_dataframe_analysis(
          parameter_init = sub_list_dir_2[1],
          parameter_final = sub_list_dir_2[length(sub_list_dir_2)],
          fig.path = parameters_child_global$fig.path,
          parameter_fact = opts$fact,
          parameter_colnames_to_keep = parameter_colnames_to_keep_fact,
          shapefile_fix = shapefile.fix,
          continent = continent,
          coverage = TRUE,
          parameter_resolution_filter = parameters_child_global$parameter_resolution_filter,
          parameter_filtering = parameters_child_global$parameter_filtering,
          parameter_titre_dataset_1 = "Initial_data",
          parameter_titre_dataset_2 = entity$identifiers[["id"]],
          parameter_geographical_dimension_groupping = "gridtype",
          unique_analyse = FALSE
        )

        new_path <- file.path(parameters_child_global$fig.path, paste0("/Comparison/initfinal_", "Initial_data", "_", entity$identifiers[["id"]]))
        dir.create(new_path, recursive = TRUE)
        child_env_first_to_last_result$fig.path <- new_path
        child_env_first_to_last_result$step_title_t_f <- FALSE
        child_env_first_to_last_result$parameter_titre_dataset_1 <- "Initial_data"
        child_env_first_to_last_result$parameter_titre_dataset_2 <- entity$identifiers[["id"]]
        child_env_first_to_last_result$child_header <- "#"
        cwp_save_object(child_env_first_to_last_result, path_to_qs_summary)
        rm(child_env_first_to_last_result)
        gc()
      }

      sub_list_dir_3 <- dirname(sub_list_dir_2)

      if (usesave && file.exists(path_to_process_fisheries_data_list)) {
        futile.logger::flog.info("Using saved data for %s", path_to_process_fisheries_data_list)
      } else {
        if (opts$fact == "effort") {
          process_fisheries_data_list <- CWP.dataset::process_fisheries_effort_data(sub_list_dir_3, parameter_filtering)
        } else {
          process_fisheries_data_list <- CWP.dataset::process_fisheries_data(sub_list_dir_3, parameter_fact = "catch", parameter_filtering)
        }
        cwp_save_object(process_fisheries_data_list, path_to_process_fisheries_data_list)
        rm(process_fisheries_data_list)
        gc()
      }
      futile.logger::flog.info("Processed process_fisheries_data_list")

      # Comparison of each step with the next one, one file per comparison
      all_list <- NULL
      if (sizepdf %in% c("long", "middle")) {
        all_list <- lapply(seq_len(length(sub_list_dir_3) - 1), function(i) {
          out_file <- file.path(prefix, sprintf("comparison_step_%02d.rds", i))
          if (usesave && file.exists(out_file)) {
            futile.logger::flog.info("comparison_step_%02d.rds already exists, using the cached data", i)
          } else {
            res_i <- CWP.dataset::function_multiple_comparison(
              i,
              parameter_short         = FALSE,
              sub_list_dir            = sub_list_dir_3,
              shapefile.fix           = shapefile.fix,
              continent               = continent,
              parameters_child_global = parameters_child_global,
              fig.path                = prefix,
              coverage                = coverage
            )
            cwp_save_object(res_i, file = out_file)
            rm(res_i)
            gc()
          }
          as.character(fs::path_abs(out_file))
        })
        futile.logger::flog.info("all_list processed")
      }

      # What the chapters of the report get (see build_book()): the paths of
      # the saved analyses and a few values, nothing from this environment
      report_file <- paste0(prefix, "report_data.rds")
      cwp_save_object(list(
        fig.path = new_path,
        parameter_filtering = parameter_filtering,
        parameter_resolution_filter = parameter_resolution_filter,
        sub_list_dir_3 = sub_list_dir_3,
        all_list = all_list,
        path_to_qs_final = path_to_qs_final,
        path_to_qs_summary = path_to_qs_summary,
        path_to_process_fisheries_data_list = path_to_process_fisheries_data_list,
        plotting_type = "view",
        tmap_mode = "view",
        parameter_titre_dataset_1 = entity$identifiers[["id"]],
        explorer_script = explorer_script,
        explorer_info = explorer_info
      ), report_file)
      rm(all_list)
      gc()

      if (is.null(nameoutput)) {
        nameoutput <- paste0(prefix, "recappdf")
      }

      flextable::set_flextable_defaults(fonts_ignore = TRUE)
      base::options(knitr.duplicate.label = "allow")
      # All the chapters in this session (in new sessions, the numbers of the
      # figures and tables repeat from a chapter to the next), in the
      # directory of the entity
      futile.logger::flog.info("gitbook")
      CWP.dataset::build_book(
        master_qs_rel = report_file,
        output_format = "bookdown::gitbook",
        output_dir = nameoutput,
        new_session = FALSE,
        root = getwd()
      )

      # Link to the explorer at the top of the pages
      tryCatch(cwp_add_explorer_box(nameoutput, explorer_info), error = function(e) {
        futile.logger::flog.warn(
          "Link to the explorer not added to the report: %s",
          conditionMessage(e)
        )
      })

      gc()
      if (pdf_render_available) {
        futile.logger::flog.info("pdfdocument")
        tryCatch(
          {
            CWP.dataset::build_book(
              master_qs_rel = report_file,
              output_format = "bookdown::pdf_document2",
              output_dir = nameoutput,
              new_session = FALSE,
              root = getwd()
            )
          },
          error = function(e) {
            futile.logger::flog.warn(
              "Echec du rendu PDF pour %s : %s",
              entity_dir,
              conditionMessage(e)
            )
          }
        )
      }

      unlink("_bookdown.yml")
      nameoutput <- NULL

      futile.logger::flog.info("Rendered and uploaded report for entity: %s", entity_dir)
    }

    futile.logger::flog.info("entity: %s is done", entity_dir)
  }
  try(setwd(ancient_wd))
  futile.logger::flog.info("Finished Summarising_step function")
}
