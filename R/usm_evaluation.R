#' USMEvaluation class
#'
#' @description
#' Internal class. Detects USMs (situations) where the model performance
#' on a given variable is very degraded compared to a reference version,
#' relative to the overall performance of the species on that variable.
#' Instantiated internally by \code{\link{evaluate}}.
#'
#' @details
#' For each variable and each USM, the following ratio is computed:
#'
#' \deqn{RMSE\_ratio = 100 \times
#' \frac{RMSE_{eval} - RMSE_{ref}}{RMSE_{species}}}
#'
#' where:
#' \itemize{
#'   \item \code{RMSE_eval}: RMSE of the evaluated version, for the variable,
#'   on that USM.
#'   \item \code{RMSE_ref}: RMSE of the reference version, for the variable,
#'   on that USM.
#'   \item \code{RMSE_species}: RMSE of the evaluated version, for the
#'   variable, computed on the whole species (all USMs together).
#' }
#'
#' A USM is considered as **not passing the test** if, for at least one
#' variable:
#' \itemize{
#'   \item \code{RMSE_ratio > ratio_threshold} (default 50%), OR
#'   \item more than \code{max_degraded_vars} (default 3) variables have
#'   \code{RMSE_ratio > degraded_threshold} (default 20%) on that USM.
#' }
#'
#' There is no minimum number of observations per USM. However, a variable
#' that is not tested at the species level (fewer than 10 observations over
#' the whole species, see \code{rrmse_comparison()}) is not tested on the
#' USMs of that species either.
#'
#' The class can be used in two ways:
#' \itemize{
#'   \item Driven by \code{eval_workspace}/\code{workspace}, like
#'   \code{SpeciesEvaluation}: create with \code{eval_workspace} (or a
#'   pre-built \code{workspace}), then call \code{run()}.
#'   \item Manually, by directly providing \code{stats_usm} and
#'   \code{stats_species} (or a pre-computed \code{data}) for a single
#'   species, useful for unit testing.
#' }
#'
#' @keywords internal
USMEvaluation <- R6::R6Class("USMEvaluation", # nolint: object_name_linter
  private = list(
    eval_mode = FALSE,
    eval_workspace = NULL,
    species_filter = NULL,
    usms = NULL,
    var2exclude = NULL,
    percentage = NULL,
    tolerance = NULL,
    output_dir = NULL,
    backend = NULL,
    workspace = NULL,
    logger = NULL,
    species_evaluation = NULL,
    data = list(),
    deteriorated_usm = list(),
    no_reference_species = character(0),
    ratio_threshold = NULL,
    degraded_threshold = NULL,
    max_degraded_vars = NULL,

    # Per-species USM pass/fail counts, used by both `summary()` (console
    # report) and `export()` (`usm_summary.csv`).
    usm_summary_table = function() {
      failed <- self$failed_usms
      all_species <- names(private$data)

      summary_table <- dplyr::bind_rows(lapply(all_species, function(spec) {
        all_usms <- unique(private$data[[spec]]$situation)
        n_failed <- sum(failed$species == spec)

        data.frame(
          species = spec,
          total_usms = length(all_usms),
          failed_usms = n_failed,
          passed_usms = length(all_usms) - n_failed,
          stringsAsFactors = FALSE
        )
      }))
      dplyr::arrange(summary_table, dplyr::desc(.data$failed_usms))
    },

    # If a SpeciesEvaluation instance was injected and it has already
    # computed statistics for this species (i.e. it was run() before this
    # USMEvaluation), reuse them instead of re-reading the sim/obs/ref data
    # and recomputing the same CroPlotR summary() twice more.
    get_cached_stats = function(species) {
      if (is.null(private$species_evaluation)) {
        return(NULL)
      }
      cached <- private$species_evaluation$get_species_stats(species)
      if (is.null(cached$stats) || is.null(cached$stats_usm)) {
        return(NULL)
      }
      list(stats_species = cached$stats, stats_usm = cached$stats_usm)
    },
    # Keeps only the per-USM stats of variables tested at the species level,
    # i.e. with enough observations over the whole species. Uses the
    # reference group's n_obs, like rrmse_comparison().
    filter_species_tested_vars = function(stats_usm, stats_species) {
      group <- if ("reference" %in% stats_species$group) {
        "reference"
      } else {
        "evaluated"
      }
      tested_vars <- stats_species |>
        dplyr::filter(
          .data$group == group, has_enough_obs(as.numeric(.data$n_obs))
        ) |>
        dplyr::pull("variable")
      dplyr::filter(stats_usm, .data$variable %in% tested_vars)
    },
    compute_ratio = function(species, stats_usm, stats_species) {
      stats_usm <- private$filter_species_tested_vars(stats_usm, stats_species)
      ref_usm <- dplyr::filter(stats_usm, .data$group == "reference")
      eval_usm <- dplyr::filter(stats_usm, .data$group == "evaluated")

      species_rmse <- stats_species |>
        dplyr::filter(.data$group == "evaluated") |>
        dplyr::mutate(rmse_species = as.numeric(.data$RMSE)) |>
        dplyr::select("variable", "rmse_species")

      res <- eval_usm |>
        dplyr::left_join(ref_usm, by = c("situation", "variable")) |>
        dplyr::mutate(
          rmse_eval = as.numeric(.data$RMSE.x),
          rmse_ref = as.numeric(.data$RMSE.y),
          n_obs = as.numeric(.data$n_obs.y)
        ) |>
        dplyr::left_join(species_rmse, by = "variable") |>
        dplyr::filter(
          is.finite(.data$rmse_eval), is.finite(.data$rmse_ref),
          is.finite(.data$rmse_species), .data$rmse_species != 0,
          !is.na(.data$variable), !is.na(.data$situation)
        ) |>
        dplyr::mutate(
          rmse_ratio = round(
            100 * (.data$rmse_eval - .data$rmse_ref) / .data$rmse_species, # nolint: line_length_linter
            2
          )
        ) |>
        dplyr::filter(is.finite(.data$rmse_ratio)) |>
        dplyr::select(
          "situation", "variable",
          "rmse_eval", "rmse_ref", "rmse_species",
          "rmse_ratio", "n_obs"
        )

      if (!is.null(species)) {
        res <- dplyr::mutate(res, species = species)
      }
      res |>
        dplyr::arrange(dplyr::desc(.data$rmse_ratio)) |>
        dplyr::collect()
    },
    get_species_to_evaluate = function() {
      private$logger$debug("Getting species to evaluate...")
      species <- private$workspace$get_species()

      private$logger$debug("Filtering species based on config...")
      species <- private$filter_species_config(species)
      private$logger$debug("Filtering species based on USMs in config...")
      species <- private$filter_species_usms(species)

      private$logger$debug("Species to evaluate: ")
      private$logger$debug(toString(species))

      species
    },
    filter_species_config = function(species) {
      if (is.null(private$species_filter)) {
        return(species)
      }
      intersect(species, private$species_filter)
    },
    filter_species_usms = function(species) {
      if (is.null(private$usms)) {
        return(species)
      }

      species <- species[
        vapply(species, function(sp) {
          private$logger$debug(sprintf("Checking USMs for species %s...", sp))
          species_usms <- private$workspace$get_species_situations(
            sp, private$usms
          )
          private$logger$debug(sprintf(
            "Species %s has USMs: %s",
            sp, toString(unique(species_usms$situation))
          ))
          length(species_usms) > 0
        }, FUN.VALUE = logical(1))
      ]
      species
    },
    gen_usm_stats = function(species) {
      cached <- private$get_cached_stats(species)
      if (!is.null(cached)) {
        private$logger$info(
          "Reusing statistics already computed by SpeciesEvaluation for ",
          species
        )
        return(cached)
      }

      private$logger$info(
        "Generating RMSE and rRMSE per USM for species ",
        species
      )
      eval_data <- read_split_eval_data(
        private$workspace, species, usms = private$usms,
        var2exclude = private$var2exclude
      )
      private$logger$info("Generating RMSE statistics for ", species)
      stats_species <- compute_eval_stats(eval_data)
      private$logger$info("Generating RMSE and rRMSE per USM for ", species)
      stats_usm <- compute_eval_stats(
        eval_data,
        all_situations = FALSE, stats = c("RMSE", "rRMSE", "n_obs")
      )
      rm(eval_data)
      gc()
      list(
        stats_species = stats_species,
        stats_usm = stats_usm
      )
    },
    gen_usm_comparisons = function(species) {
      private$logger$info(
        "Generating RMSE per USM comparison for ",
        length(species),
        " species."
      )
      results <- private$backend$run(
        length(species),
        function(i) {
          spec <- species[i]
          stats <- private$gen_usm_stats(spec)
          private$logger$info("Comparing rRMSE per usm for species ", spec)
          if (is.null(stats$stats_usm)) {
            private$logger$warn(
              "No stats generated for species ", spec, ". Skipping."
            )
            return(NULL)
          }
          if (!has_reference_stats(stats$stats_usm)) {
            private$logger$warn(
              "No reference simulation data for species ", spec,
              ". Skipping."
            )
            return(list(species = spec, no_reference = TRUE))
          }
          if (is.null(stats$stats_species)) {
            private$logger$warn(
              "No species-level stats generated for species ", spec,
              ". Skipping."
            )
            stats_usm <- stats$stats_usm
            ratio <- NULL
          } else {
            stats_usm <- private$filter_species_tested_vars(
              stats$stats_usm, stats$stats_species
            )
            ratio <- private$compute_ratio(
              spec, stats_usm, stats$stats_species
            )
          }
          deteriorated_usm <- deteriorated_usm_comparison(
            species = spec,
            stats = stats_usm,
            percentage = private$percentage,
            tolerance = private$tolerance
          )
          list(
            species = spec,
            deteriorated_usm = deteriorated_usm,
            data = ratio
          )
        }
      )
      results <- Filter(Negate(is.null), results)
      for (res in results) {
        if (isTRUE(res$no_reference)) {
          private$no_reference_species <- c(
            private$no_reference_species, res$species
          )
          next
        }
        private$data[[res$species]] <- res$data
        if (nrow(res$deteriorated_usm) > 0) {
          private$deteriorated_usm[[res$species]] <- res$deteriorated_usm
          private$logger$info(
            "Deteriorated USM for species ", res$species, " generated"
          )
        }
      }
      invisible(NULL)
    }
  ),
  active = list(
    #' @field degraded_vars
    #' Data frame of variable/USM combinations (across all species) where
    #' \code{rmse_ratio} exceeds \code{degraded_threshold} (default 20%).
    degraded_vars = function() {
      self$get_data() |>
        dplyr::filter(.data$rmse_ratio > private$degraded_threshold)
    },

    #' @field critical_vars
    #' Data frame of variable/USM combinations (across all species) where
    #' \code{rmse_ratio} exceeds \code{ratio_threshold} (default 50%).
    critical_vars = function() {
      self$get_data() |>
        dplyr::filter(.data$rmse_ratio > private$ratio_threshold)
    },

    #' @field failed_usms
    #' Data frame with columns \code{species}/\code{situation} for USMs that
    #' do not pass the test: either at least one variable with a ratio above
    #' \code{ratio_threshold}, or more than \code{max_degraded_vars} variables
    #' above \code{degraded_threshold}.
    failed_usms = function() {
      if (self$is_empty) {
        return(
          data.frame(
            species = character(0),
            situation = character(0),
            stringsAsFactors = FALSE
          )
        )
      }

      critical_usms <- dplyr::distinct(
        self$critical_vars, .data$species, .data$situation
      )

      many_degraded_usms <- self$degraded_vars |>
        dplyr::count(.data$species, .data$situation) |>
        dplyr::filter(.data$n > private$max_degraded_vars) |>
        dplyr::distinct(.data$species, .data$situation)

      dplyr::distinct(dplyr::bind_rows(critical_usms, many_degraded_usms))
    },

    #' @field success
    #' TRUE if the USM evaluation is successful, i.e. no USM failed the test
    #' for any species.
    success = function() {
      nrow(self$failed_usms) == 0
    },

    #' @field is_empty
    #' TRUE if there is no data to evaluate.
    is_empty = function() isTRUE(length(private$data) == 0),

    #' @field skip_reason
    #' Why no USM was evaluated (e.g. \code{"no reference data"}), or NULL
    #' if at least one species was evaluated.
    skip_reason = function() {
      if (!self$is_empty) return(NULL)
      if (length(private$no_reference_species) > 0) {
        "no reference data"
      } else {
        "no data to evaluate"
      }
    }
  ),
  public = list(
    #' @description
    #' Create a new USMEvaluation object.
    #' @param eval_workspace Path to the evaluation workspace. Only used to
    #' build a default `workspace` when one isn't supplied. Providing this
    #' or `workspace` selects the evaluation mode; otherwise the object is
    #' built in manual mode from `data`/`stats_usm`+`stats_species`.
    #' @param species_filter Optional character vector of species to
    #' evaluate.
    #' @param usms Optional character vector of USMs to evaluate.
    #' @param var2exclude Optional character vector of variables to exclude.
    #' @param percentage Threshold (%) above which a variable is flagged as
    #' deteriorated vs. the reference.
    #' @param tolerance Tolerance (%) on the rRMSE ratio under which a
    #' variable is flagged as unchanged vs. the reference.
    #' @param output_dir Output directory for the CSV export.
    #' @param parallel,cores Parallel execution options. Only used to build
    #' a default `backend` when one isn't supplied.
    #' @param workspace An optional EvalWorkspace object. If not provided, a
    #' new EvalWorkspace will be created from `eval_workspace`.
    #' @param backend An optional ParallelBackend object for parallel
    #' processing. If not provided, a new ParallelBackend will be created
    #' from `parallel`/`cores`.
    #' @param logger An optional logger object for logging messages. If not
    #' provided, the default logger will be used.
    #' @param species_evaluation Optional \code{SpeciesEvaluation} instance.
    #' If provided and already \code{run()}, its per-species statistics are
    #' reused instead of being recomputed from scratch (avoids re-reading
    #' the sim/obs/ref data and re-running CroPlotR's \code{summary()} for
    #' each species). Falls back to computing statistics independently for
    #' any species not found in \code{species_evaluation} (e.g. if it
    #' hasn't been run yet).
    #' @param ratio_threshold Numeric threshold (%) above which a single
    #' variable makes the USM fail. Default 50.
    #' @param degraded_threshold Numeric threshold (%) above which a variable
    #' is considered degraded. Default 20.
    #' @param max_degraded_vars Maximum number of degraded variables (ratio >
    #' \code{degraded_threshold}) tolerated per USM before it is considered
    #' failed. Default 3 (i.e. fails starting at 4 degraded variables).
    #' @param species Optional species name, used in manual mode (ignored in
    #' evaluation mode).
    #' @param stats_usm Manual mode: data frame of per-USM stats (RMSE,
    #' n_obs), for \code{evaluated} and \code{reference} groups, e.g. as
    #' returned by CroPlotR's summary method with \code{all_situations =
    #' FALSE, stats = c("RMSE", "n_obs")}.
    #' @param stats_species Manual mode: data frame of species-level stats
    #' (RMSE, n_obs), e.g. as returned by CroPlotR's summary method with
    #' \code{all_situations = TRUE} (default).
    #' @param data Manual mode: optional pre-computed data frame (bypasses
    #' \code{stats_usm}/\code{stats_species} computation).
    initialize = function(eval_workspace = NULL,
                          species_filter = NULL,
                          usms = NULL,
                          var2exclude = NULL,
                          percentage = 5,
                          tolerance = default_tolerance,
                          output_dir = NULL,
                          parallel = FALSE,
                          cores = NA,
                          workspace = NULL,
                          backend = NULL,
                          logger = default_logger,
                          species_evaluation = NULL,
                          ratio_threshold = 50,
                          degraded_threshold = 20,
                          max_degraded_vars = 3,
                          species = NULL,
                          stats_usm = NULL,
                          stats_species = NULL,
                          data = NULL) {
      private$ratio_threshold <- ratio_threshold
      private$degraded_threshold <- degraded_threshold
      private$max_degraded_vars <- max_degraded_vars

      if (!is.null(eval_workspace) || !is.null(workspace)) {
        private$eval_mode <- TRUE
        private$eval_workspace <- eval_workspace
        private$species_filter <- species_filter
        private$usms <- usms
        private$var2exclude <- var2exclude
        private$percentage <- percentage
        private$tolerance <- tolerance
        private$output_dir <- output_dir
        private$backend <- backend %||% ParallelBackend$new(parallel, cores)
        private$workspace <- workspace %||% EvalWorkspace$new(eval_workspace)
        private$logger <- logger
        private$species_evaluation <- species_evaluation
        return(invisible(self))
      }

      if (!is.null(data)) {
        private$data[[species %||% "1"]] <- data |>
          dplyr::arrange(dplyr::desc(.data$rmse_ratio)) |>
          dplyr::collect()
      } else if (!is.null(stats_usm) && !is.null(stats_species)) {
        private$data[[species %||% "1"]] <- private$compute_ratio(
          species, stats_usm, stats_species
        )
      } else {
        stop(
          "`eval_workspace` (or `workspace`), `data`, or `stats_usm` and ",
          "`stats_species` must be defined",
          call. = FALSE
        )
      }
    },

    #' @description
    #' Run the USM evaluation.
    #' This method computes, for each species found in the workspace
    #' (filtered according to `species_filter`/`usms`), the RMSE_ratio per
    #' variable and per USM, and stores the results internally.
    run = function() {
      if (!private$eval_mode) {
        stop(
          "`run()` requires the object to be initialized in evaluation ",
          "mode (`eval_workspace` or `workspace`)",
          call. = FALSE
        )
      }

      on.exit(
        {
          end_time <- Sys.time()
          private$logger$info(
            "USM evaluation time: ",
            format_duration(start_time, end_time)
          )
        },
        add = TRUE
      )
      start_time <- Sys.time()
      tryCatch(
        {
          private$logger$info("Starting USM evaluation...")

          species <- private$get_species_to_evaluate()

          if (length(species) == 0) {
            private$logger$info(
              "No species found to evaluate in the workspace."
            )
            return(invisible(NULL))
          }

          private$logger$info(
            "Found ", length(species), " species in workspace ",
            private$eval_workspace, ": ", format_species(species)
          )

          private$logger$info("Computing RMSE per USM comparison.")
          private$gen_usm_comparisons(species)
        },
        error = function(e) {
          private$logger$error(conditionMessage(e))
          private$logger$debug(
            paste(capture.output(rlang::last_trace()), collapse = "\n")
          )
          rlang::abort(conditionMessage(e), parent = e)
        }
      )
    },

    #' @description
    #' Return the underlying data frame (one row per variable/USM/species
    #' combination, with columns: species, situation, variable, rmse_eval,
    #' rmse_ref, rmse_species, ratio, n_obs).
    get_data = function() {
      if (self$is_empty) {
        return({
          data.frame(
            species = character(0),
            situation = character(0),
            variable = character(0),
            rmse_eval = numeric(0),
            rmse_ref = numeric(0),
            rmse_species = numeric(0),
            rmse_ratio = numeric(0),
            n_obs = integer(0),
            stringsAsFactors = FALSE
          )
        })
      }
      dplyr::bind_rows(private$data)
    },

    #' @description
    #' Export the USM evaluation data for deteriorated USMs, and a per-species
    #' USM pass/fail count summary, to CSV files.
    #'
    #' The exported files are written to the `csv` subdirectory of the
    #' configured output directory: `usm_thresholds.csv` (the
    #' \code{ratio_threshold}/\code{degraded_threshold}/
    #' \code{max_degraded_vars} this evaluation was configured with, so
    #' downstream reports can explain what "failed" means for this run),
    #' `Deteriorated_USM.csv` (only if at least one USM has deteriorated
    #' data), `usm_summary.csv` (species, total USMs, failed USMs, passed
    #' USMs), and `failed_usms.csv` (species, situation - the same USMs
    #' counted as "failed" in `usm_summary.csv` and reported by
    #' \code{summary()}, i.e. \code{self$failed_usms}; only written if at
    #' least one USM failed).
    export = function() {
      private$logger$info("Exporting USM evaluation data")

      safe_write_csv(
        data.frame(
          ratio_threshold = private$ratio_threshold,
          degraded_threshold = private$degraded_threshold,
          max_degraded_vars = private$max_degraded_vars
        ),
        csv_output_path(private$output_dir, "usm_thresholds.csv")
      )

      if (!self$is_empty) {
        safe_write_csv(
          private$usm_summary_table(),
          csv_output_path(private$output_dir, "usm_summary.csv")
        )
        if (nrow(self$failed_usms) > 0) {
          safe_write_csv(
            self$failed_usms,
            csv_output_path(private$output_dir, "failed_usms.csv")
          )
        }
      }

      deteriorated_data <- do.call(rbind, private$deteriorated_usm)

      if (is.null(deteriorated_data)) {
        private$logger$info("No deteriorated USM data to export")

        return(invisible(NULL))
      }

      usm_eval_data <- self$get_data()

      merged_data <- dplyr::left_join(
        deteriorated_data,
        usm_eval_data,
        by = c("species", "situation", "variable", "n_obs")
      )

      if (nrow(merged_data) == 0) {
        private$logger$info("No deteriorated USM data to export")
        return(invisible(NULL))
      }

      safe_write_csv(
        merged_data,
        csv_output_path(private$output_dir, "Deteriorated_USM.csv")
      )
    },

    #' @description
    #' Print a summary of the USM evaluation results, species by species.
    summary = function() {
      cli::cli_h1("USM comparisons (RMSE_ratio)")
      if (self$is_empty) {
        cli::cli_alert_warning("No USM evaluation data ({self$skip_reason}).")
        return(invisible(self))
      }

      failed <- self$failed_usms
      all_species <- names(private$data)
      failed_species <- unique(failed$species)
      passed_species <- setdiff(all_species, failed_species)

      for (spec in all_species) {
        spec_data <- private$data[[spec]]
        spec_failed <- failed |>
          dplyr::filter(.data$species == spec) |>
          dplyr::pull("situation")
        all_usms <- unique(spec_data$situation)
        spec_passed <- setdiff(all_usms, spec_failed)

        cli_species_rule(spec)
        div_id <- cli_indent_start()
        cli::cli_dl(c("Total USMs" = "{length(all_usms)}"))
        if (length(spec_failed) > 0) {
          cli::cli_li("{.strong {length(spec_failed)} failed}")
          cli::cli_text(cli::col_red("{toString(spec_failed)}"))
          cli::cli_li("{.strong {length(spec_passed)} passed}")
        } else {
          cli_indent_text(paste(
            cli::col_green(cli::symbol$tick),
            cli::col_green(sprintf("All %d USMs passed", length(spec_passed)))
          ))
        }
        cli_indent_end(div_id)
      }

      cli::cli_h2("Summary")
      cli::cli_text("The following species have at least one failed USM:")
      cli::cli_ul()
      cli::cli_li(
        "{.strong Failed} (RMSE_ratio > {private$ratio_threshold}%, or more
        than {private$max_degraded_vars} variables >
        {private$degraded_threshold}%): {format_species(failed_species)}"
      )
      cli::cli_li(
        "{.strong Passed} (all USMs ok): {format_species(passed_species)}"
      )
      if (length(private$no_reference_species) > 0) {
        cli::cli_li(
          "{.strong No reference data} (not evaluated):
          {format_species(private$no_reference_species)}"
        )
      }
      cli::cli_end()

      if (length(failed_species) > 0) {
        cli::cli_alert_danger("Found at least one failed USM")
      } else {
        cli::cli_alert_success("All USMs passed for all species")
      }

      cli::cli_rule()

      invisible(self)
    }
  )
)
