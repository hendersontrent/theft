#------------------- Helper functions to reduce length -------------

#--------
# catch22
#--------

calc_catch22 <- function(data, catch24){
  key_vars <- tsibble::key_vars(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, tsibble::index_var(data))]

  outData <- data %>%
    dplyr::reframe(Rcatch22::catch22_all(!!dplyr::sym(vals_col),
                                         catch24 = catch24), .by = key_vars) %>%
    dplyr::mutate(feature_set = "catch22")

  return(outData)
}

#-------
# feasts
#-------

calc_feasts <- function(data){
  key_vars <- tsibble::key_vars(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, tsibble::index_var(data))]

  outData <- data %>%
    fabletools::features(!!dplyr::sym(vals_col),
                         features = fabletools::feature_set(pkgs = "feasts")) %>%
    tidyr::gather("names", "values", -dplyr::all_of(key_vars)) %>%
    dplyr::mutate(feature_set = "feasts")

  return(outData)
}

#-----------
# tsfeatures
#-----------

calc_tsfeatures <- function(data, use_compengine, n_jobs){
  parallel <- n_jobs >= 2

  key_vars <- tsibble::key_vars(data)
  idx_var <- tsibble::index_var(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, idx_var)]

  # Split into one series per unique combination of all key variables (not just the first)

  grouped <- data %>%
    as.data.frame() %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(c(key_vars, idx_var)))) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(key_vars)))

  the_names <- dplyr::group_keys(grouped)

  ts_list <- lapply(dplyr::group_split(grouped), function(x){
    stats::ts(x[[vals_col]])
  })

  featureList <- c("frequency", "stl_features", "entropy", "acf_features",
                   "arch_stat", "crossing_points", "flat_spots",
                   "heterogeneity", "holt_parameters", "hurst",
                   "lumpiness", "max_kl_shift", "max_level_shift", "max_var_shift",
                   "nonlinearity", "pacf_features", "stability", "unitroot_kpss",
                   "unitroot_pp", "embed2_incircle", "firstzero_ac",
                   "histogram_mode", "localsimple_taures", "sampenc",
                   "spreadrandomlocal_meantaul")

  if(use_compengine){
    featureList <- append(featureList, "compengine")
  }

  outData <- try(tsfeatures::tsfeatures(ts_list, features = featureList, parallel = parallel))

  # Retry on the original series (not the try-error object) without compengine

  if(inherits(outData, "try-error") && use_compengine){
    message("Removing 'compengine' features from tsfeatures due to error. Recomputing with reduced set...")
    featureList <- featureList[!featureList %in% c("compengine")]
    outData <- tsfeatures::tsfeatures(ts_list, features = featureList, parallel = parallel)
  }

  if(inherits(outData, "try-error")){
    stop("tsfeatures failed: ", conditionMessage(attr(outData, "condition")))
  }

  outData <- cbind(the_names, outData) %>%
    tidyr::pivot_longer(!dplyr::all_of(key_vars), names_to = "names", values_to = "values") %>%
    dplyr::mutate(feature_set = "tsfeatures")

  return(outData)
}

#--------
# tsfresh
#--------

calc_tsfresh <- function(data, cleanup, n_jobs = 0, warn = TRUE){
  mywarn <- ifelse(warn, "Yes", "No")

  key_vars <- tsibble::key_vars(data)
  idx_var <- tsibble::index_var(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, idx_var)]

  # Give each unique combination of all key variables its own integer ID for tsfresh

  lookup <- data %>%
    as.data.frame() %>%
    dplyr::select(dplyr::all_of(key_vars)) %>%
    dplyr::distinct() %>%
    dplyr::mutate(theft_series_id = dplyr::row_number())

  tsfresh_calculator <- function(){}
  reticulate::source_python(system.file("python", "tsfresh_calculator.py", package = "theft"))

  temp <- data %>%
    as.data.frame() %>%
    dplyr::inner_join(lookup, by = key_vars) %>%
    dplyr::arrange(.data$theft_series_id, !!dplyr::sym(idx_var)) %>%
    dplyr::select(c("theft_series_id", dplyr::all_of(c(idx_var, vals_col))))

  if(cleanup == "Yes"){
    if(length(key_vars) < 2){
      stop("tsfresh_cleanup = TRUE requires a class label as the second key variable of `data` as tsfresh's relevance filter is supervised.")
    }

    classes <- lookup %>%
      dplyr::select(c("theft_series_id", dplyr::all_of(key_vars[2]))) %>%
      dplyr::rename(group = dplyr::all_of(key_vars[2])) %>%
      dplyr::mutate(group = as.character(.data$group))
  } else{
    classes <- NULL
  }

  # tsfresh returns one row per series ID (sorted by ID), so join back on the ID rather than by position

  outData <- tsfresh_calculator(timeseries = temp, column_id = "theft_series_id",
                                column_sort = idx_var,
                                cleanup = cleanup, n_jobs = n_jobs, warn = mywarn,
                                classes = classes) %>%
    tidyr::gather("names", "values", -c("theft_series_id")) %>%
    dplyr::inner_join(lookup, by = "theft_series_id") %>%
    dplyr::select(-c("theft_series_id")) %>%
    dplyr::mutate(feature_set = "tsfresh")

  return(outData)
}

#------
# TSFEL
#------

calc_tsfel <- function(data, n_jobs, warn){
  mywarn <- ifelse(warn, "Yes", "No")

  key_vars <- tsibble::key_vars(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, tsibble::index_var(data))]

  tsfel_calculator <- function(){}
  reticulate::source_python(system.file("python", "tsfel_calculator.py", package = "theft"))

  outData <- data %>%
    dplyr::reframe(tsfel_calculator(!!dplyr::sym(vals_col),
                                    n_jobs = n_jobs, warn = mywarn),
                   .by = dplyr::all_of(key_vars)) %>%
    tidyr::gather("names", "values", -dplyr::all_of(key_vars)) %>%
    dplyr::mutate(feature_set = "TSFEL")

  return(outData)
}

#-----
# Kats
#-----

calc_kats <- function(data, warn){
  mywarn <- ifelse(warn, "Yes", "No")

  key_vars <- tsibble::key_vars(data)
  idx_var <- tsibble::index_var(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, idx_var)]

  kats_calculator <- function(){}
  reticulate::source_python(system.file("python", "kats_calculator.py", package = "theft"))

  # Map the sorted index values to dates so every series keeps its time order (Kats sorts by date)

  unique_times <- data %>%
    as.data.frame() %>%
    dplyr::select(!!dplyr::sym(idx_var)) %>%
    dplyr::distinct() %>%
    dplyr::pull(!!dplyr::sym(idx_var)) %>%
    sort()

  datetimes <- data.frame(timepoint = unique_times) %>%
    dplyr::mutate(time = seq(as.Date("1800-01-01"), by = "day", length.out = length(unique_times)))

  colnames(datetimes) <- c(idx_var, "time")

  outData <- data %>%
    dplyr::inner_join(datetimes) %>%
    dplyr::select(-!!dplyr::sym(idx_var)) %>%
    dplyr::reframe(results = list(kats_calculator(timepoints = .data$time,
                                                  values = !!dplyr::sym(vals_col),
                                                  warn = mywarn)),
                   .by = dplyr::all_of(key_vars)) %>%
    tidyr::unnest_wider(!!dplyr::sym("results")) %>%
    tidyr::gather("names", "values", -dplyr::all_of(key_vars)) %>%
    dplyr::mutate(feature_set = "Kats")

  return(outData)
}

#------
# hctsa
#------

calc_hctsa <- function(data, warn, n_jobs = 0){
  mywarn <- ifelse(warn, "Yes", "No")

  key_vars <- tsibble::key_vars(data)
  idx_var <- tsibble::index_var(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, idx_var)]

  pyhctsa_calculator <- function(){}
  reticulate::source_python(system.file("python", "pyhctsa_calculator.py", package = "theft"))

  # One time-ordered vector per unique combination of all key variables

  grouped <- data %>%
    as.data.frame() %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(c(key_vars, idx_var)))) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(key_vars)))

  the_names <- dplyr::group_keys(grouped)

  ts_list <- lapply(dplyr::group_split(grouped), function(x){
    as.numeric(x[[vals_col]])
  })

  outData <- pyhctsa_calculator(ts_list, mywarn, n_jobs = as.integer(n_jobs))

  outData <- outData %>%
    dplyr::select(dplyr::where(is.numeric))

  outData <- cbind(the_names, outData) %>%
    tidyr::pivot_longer(cols = !dplyr::all_of(key_vars), names_to = "names", values_to = "values") %>%
    dplyr::mutate(feature_set = "hctsa")

  return(outData)
}

#-----
# User
#-----

calc_user <- function(data, features){
  key_vars <- tsibble::key_vars(data)
  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, tsibble::index_var(data))]

  outData <- data %>%
    dplyr::reframe(dplyr::across(dplyr::all_of(vals_col), .fns = features),
                   .by = key_vars)

  colnames(outData) <- c(key_vars, names(features))
  key_var_count <- length(key_vars) + 1
  col_count <- ncol(outData)
  cols <- key_var_count:col_count

  outData <- outData %>%
    tidyr::pivot_longer(cols = dplyr::all_of(cols), names_to = "names", values_to = "values") %>%
    dplyr::mutate(feature_set = "User")

  return(outData)
}

#--------------
# Key handling
#--------------

# Give a tbl_ts with no key (a single time series) an ID key of 1, keeping its index and interval

add_series_id <- function(data){
  idx_var <- tsibble::index_var(data)
  id_name <- if("id" %in% colnames(data)) ".theft_id" else "id" # Renamed to "id" in the output
  interval <- if(tsibble::is_regular(data)) tsibble::interval(data) else FALSE

  out <- dplyr::as_tibble(data)
  out[[id_name]] <- 1L

  out <- tsibble::build_tsibble(out, key = dplyr::all_of(id_name), index = !!rlang::sym(idx_var),
                                interval = interval)

  return(out)
}

# Paste the values of several key variables into one ID per row

combine_keys <- function(data, keys){
  do.call(paste, c(unname(as.list(as.data.frame(data)[keys])), sep = "_"))
}

#------------------- Main exported calculation function ------------

#' Compute features on an input time series dataset
#'
#' @importFrom rlang .data :=
#' @importFrom dplyr group_by filter ungroup bind_rows across all_of select rename %>% mutate sym
#' @importFrom tsibble key_vars index_var
#' @param data \code{tbl_ts} containing the time series data, with one numeric measured variable. Each unique combination of the key variables is a time series. The first key variable becomes the \code{id} column of the output and the second (if there is one) the \code{group} column. Any further key variables are combined with the first into \code{id} (separated by \code{"_"}) so that each time series keeps a unique \code{id}. A \code{tbl_ts} with no key is treated as a single time series with \code{id} 1. Time series containing missing or non-finite values are removed, and a warning is given for time series with implicit gaps in their time index (see \code{tsibble::has_gaps}), as their observations are treated as consecutive
#' @param feature_set \code{character} or \code{vector} of \code{character} denoting the set of time-series features to calculate. Can be one or more of \code{"catch22"}, \code{"feasts"}, \code{"tsfeatures"}, \code{"tsfresh"}, \code{"tsfel"}, \code{"kats"}, \code{"hctsa"}, \code{"quantiles"}, \code{"moments"}, \code{"fftquantiles"}, and \code{"fft"}. Any other name is an error
#' @param features named \code{list} containing a set of user-supplied functions to calculate on \code{data}. Each function should take a single argument which is the time series. Defaults to \code{NULL} for no manually-specified features. Each list entry must have a name as \code{calculate_features} looks for these to name the features. If you don't want to use the existing feature sets and only compute those passed to \code{features}, set \code{feature_set = NULL}
#' @param catch24 \code{Boolean} specifying whether to compute \code{catch24} in addition to \code{catch22} if \code{catch22} is one of the feature sets selected. Defaults to \code{FALSE}
#' @param tsfresh_cleanup \code{Boolean} specifying whether to use the in-built \code{tsfresh} relevant feature filter or not. Defaults to \code{FALSE}. The filter is supervised, so it requires a class label as the second key variable of \code{data}. As it uses the class labels of every time series, evaluating the selected features with a classifier on the same data (e.g., with \code{theftdlc::classify}) gives optimistically biased results
#' @param use_compengine \code{Boolean} specifying whether to use the \code{"compengine"} features in \code{tsfeatures}. Defaults to \code{FALSE} to provide immense computational efficiency benefits
#' @param seed \code{integer} denoting a fixed number for R's random number generator to ensure reproducibility. Defaults to \code{123}. The caller's random number generator state is restored on exit
#' @param z_score \code{Boolean} specifying whether to z-score the time-series before computing features. Defaults to \code{FALSE}
#' @param n_jobs \code{integer} denoting the number of parallel processes to use. Defaults to \code{0} for no parallelisation
#' @param squared Deprecated and ignored. The \code{"fft"} and \code{"fftquantiles"} feature sets are now relative spectral power in fixed frequency bands (see \code{\link{fft_features}}), so there is no magnitude/squared-magnitude choice
#' @param fft_phase \code{Boolean} specifying whether the \code{"fft"} and \code{"fftquantiles"} feature sets also include each frequency band's phase, as its cosine and sine (see \code{\link{fft_features}}). Only meaningful when the series share a time origin, e.g., event-locked trials. Defaults to \code{FALSE}
#' @param warn \code{Boolean} specifying whether to produce warnings from feature set packages. Defaults to \code{TRUE}
#' @return object of class \code{feature_calculations} that contains the summary statistics for each feature
#' @author Trent Henderson
#' @export
#' @examples
#' features <- calculate_features(data = simData,
#'   feature_set = "catch22")
#'

calculate_features <- function(data, feature_set = c("catch22", "feasts", "tsfeatures",
                                                     "kats", "tsfresh", "tsfel", "hctsa",
                                                     "quantiles", "moments", "fftquantiles",
                                                     "fft"),
                               features = NULL, catch24 = FALSE,
                               tsfresh_cleanup = FALSE, use_compengine = FALSE,
                               seed = 123, z_score = FALSE, squared, n_jobs = 0,
                               warn = TRUE, fft_phase = FALSE){

  if(!inherits(data, "tbl_ts")){
    stop("As of v0.8.1 `data` must now be a `tbl_ts object`. Please convert your matrix or dataframe using `tsibble::as_tsibble` and specify your `key` and `index` variables.")
  }

  stopifnot(inherits(data, "tbl_ts"))

  key_vars <- tsibble::key_vars(data)
  idx_var <- tsibble::index_var(data)

  # A tbl_ts with no key holds a single time series, so give it an ID key like any other

  if(length(key_vars) == 0){
    data <- add_series_id(data)
    key_vars <- tsibble::key_vars(data)
  }

  vals_col <- colnames(data)[!colnames(data) %in% c(key_vars, idx_var)]

  if(length(vals_col) > 1){
    stop("Multiple measured variables detected. Please ensure there is only one measure variable in `data` outside of the `key` and `index` variables used to create the `tbl_ts` object.")
  }

  if(length(vals_col) == 0){
    stop("No measured variable detected. Please ensure there is one measure variable in `data` outside of the `key` and `index` variables used to create the `tbl_ts` object.")
  }

  if(!is.numeric(data[[vals_col]])){
    stop("The measured variable `", vals_col, "` must be numeric.")
  }

  stopifnot(n_jobs >= 0)

  if(!missing(squared)){
    warn_squared_deprecated()
  }

  feature_set <- tolower(feature_set) # Standardise names
  valid_sets <- eval(formals(calculate_features)$feature_set)
  unknown_sets <- setdiff(feature_set, valid_sets)

  if(length(unknown_sets) > 0){
    stop("Unknown feature set(s): ", paste0("\"", unknown_sets, "\"", collapse = ", "),
         ". `feature_set` can contain ", paste0("\"", valid_sets, "\"", collapse = ", "), ".")
  }

  if(length(feature_set) == 0 && is.null(features)){
    stop("Nothing to calculate. Please specify at least one feature set in `feature_set` or supply your own functions in `features`.")
  }

  # With more than two keys, the first is combined with the third onwards into the ID (the second is the group)

  if(length(key_vars) > 2){
    id_keys <- key_vars[-2]
    series_ids <- combine_keys(dplyr::distinct(as.data.frame(data)[id_keys]), id_keys)

    if(anyDuplicated(series_ids)){
      stop("`data` has more than two key variables, so `id` combines ", paste0("`", id_keys, "`", collapse = ", "),
           " separated by \"_\", but this doesn't give each time series a unique ID. Please make the key values unique without relying on \"_\".")
    }

    message("`data` has more than two key variables, so `id` combines ", paste0("`", id_keys, "`", collapse = ", "),
            " separated by \"_\" to give each time series a unique ID.")
  }

  #--------- Filter out time series with missing or non-finite values --------

  # A time series is a unique combination of all key variables

  ids_pre <- data %>%
    as.data.frame() %>%
    dplyr::select(dplyr::all_of(key_vars)) %>%
    dplyr::distinct() %>%
    nrow()

  data_re <- data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(key_vars))) %>%
    dplyr::filter(all(is.finite(.data[[vals_col]]))) %>%
    dplyr::ungroup()

  ids_post <- data_re %>%
    as.data.frame() %>%
    dplyr::select(dplyr::all_of(key_vars)) %>%
    dplyr::distinct() %>%
    nrow()

  if(ids_pre != ids_post){
    message(paste0("Removed ", ids_pre - ids_post, " time series due to non-real values."))
  }

  if(ids_post == 0){
    stop("No time series remaining to calculate features after removing IDs with non-real values.")
  }

  #--------- Check for implicit gaps in the time index --------

  # Missing time points within a series' own time range (ragged start and end times are not gaps)

  n_gappy <- sum(tsibble::has_gaps(data_re)$.gaps)

  if(n_gappy > 0){
    warning(n_gappy, ifelse(n_gappy == 1, " time series has", " time series have"),
            " implicit gaps in the time index (missing time points), so features are calculated as if the observations were consecutive. Use `tsibble::fill_gaps()` and impute the missing values, or re-index the series by observation number if the observations are meant to be consecutive.",
            call. = FALSE)
  }

  #--------- Normalise data --------

  if(z_score){
    data_re <- data_re %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(key_vars))) %>%
      dplyr::mutate(!!dplyr::sym(vals_col) := as.numeric(scale(!!dplyr::sym(vals_col)))) %>%
      dplyr::ungroup()
  }

  #--------- Feature calcs --------

  # Some features (e.g., in tsfeatures) are stochastic. Seed them, then restore the caller's RNG state on exit

  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if(had_seed){
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  }
  on.exit({
    if(had_seed){
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if(exists(".Random.seed", envir = globalenv(), inherits = FALSE)){
      rm(".Random.seed", envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed)

  results <- list()

  if("catch22" %in% feature_set){
    message("Running computations for catch22...\n")
    if(!warn){
      results[["catch22"]] <- suppressWarnings(calc_catch22(data = data_re, catch24 = catch24))
    } else{
      results[["catch22"]] <- calc_catch22(data = data_re, catch24 = catch24)
    }
  }

  if("feasts" %in% feature_set){
    message("Running computations for feasts...\n")
    if(!warn){
      results[["feasts"]] <- suppressWarnings(calc_feasts(data = data_re))
    } else{
      results[["feasts"]] <- calc_feasts(data = data_re)
    }
  }

  if("tsfeatures" %in% feature_set){
    message("Running computations for tsfeatures...\n")
    if(!warn){
      results[["tsfeatures"]] <- suppressWarnings(calc_tsfeatures(data = data_re, use_compengine = use_compengine, n_jobs = n_jobs))
    } else{
      results[["tsfeatures"]] <- calc_tsfeatures(data = data_re, use_compengine = use_compengine, n_jobs = n_jobs)
    }
  }

  if("tsfresh" %in% feature_set){

    if(tsfresh_cleanup){
      cleanuper <- "Yes"
    } else{
      cleanuper <- "No"
    }

    message("Running computations for tsfresh...\n")
    if(!warn){
      results[["tsfresh"]] <- suppressWarnings(calc_tsfresh(data = data_re, cleanup = cleanuper, n_jobs = as.integer(n_jobs), warn = warn))
    } else{
      results[["tsfresh"]] <- calc_tsfresh(data = data_re, cleanup = cleanuper, n_jobs = as.integer(n_jobs), warn = warn)
    }
  }

  if("tsfel" %in% feature_set){
    message("Running computations for TSFEL...\n")
    if(!warn){
      results[["tsfel"]] <- suppressWarnings(calc_tsfel(data = data_re, n_jobs = as.integer(n_jobs), warn = warn))
    } else{
      results[["tsfel"]] <- calc_tsfel(data = data_re, n_jobs = as.integer(n_jobs), warn = warn)
    }
  }

  if("kats" %in% feature_set){
    message("Running computations for Kats...\n")
    if(!warn){
      results[["kats"]] <- suppressWarnings(calc_kats(data = data_re, warn = warn))
    } else{
      results[["kats"]] <- calc_kats(data = data_re, warn = warn)
    }
  }

  if("hctsa" %in% feature_set){
    message("Running computations for hctsa...\n")
    if(!warn){
      results[["hctsa"]] <- suppressWarnings(calc_hctsa(data = data_re, warn = warn, n_jobs = as.integer(n_jobs)))
    } else{
      results[["hctsa"]] <- calc_hctsa(data = data_re, warn = warn, n_jobs = as.integer(n_jobs))
    }
  }

  if("quantiles" %in% feature_set){
    message("Running computations for quantiles...\n")
    if(!warn){
      results[["quantiles"]] <- suppressWarnings(
        data_re %>%
          dplyr::reframe(quantiles(!!dplyr::sym(vals_col)), .by = key_vars)
      )
    } else{
      results[["quantiles"]] <- data_re %>%
        dplyr::reframe(quantiles(!!dplyr::sym(vals_col)), .by = key_vars)
    }
  }

  if("moments" %in% feature_set){
    message("Running computations for moments...\n")
    if(!warn){
      results[["moments"]] <- suppressWarnings(
        data_re %>%
          dplyr::reframe(moments(!!dplyr::sym(vals_col)), .by = key_vars)
      )
    } else{
      results[["moments"]] <- data_re %>%
        dplyr::reframe(moments(!!dplyr::sym(vals_col)), .by = key_vars)
    }
  }

  if("fftquantiles" %in% feature_set){
    message("Running computations for fftquantiles...\n")
    if(!warn){
      results[["fftquantiles"]] <- suppressWarnings(
        data_re %>%
          dplyr::reframe(fftquantiles(!!dplyr::sym(vals_col), phase = fft_phase), .by = key_vars)
      )
    } else{
      results[["fftquantiles"]] <- data_re %>%
        dplyr::reframe(fftquantiles(!!dplyr::sym(vals_col), phase = fft_phase), .by = key_vars)
    }
  }

  if("fft" %in% feature_set){
    message("Running computations for fft...\n")
    if(!warn){
      results[["fft"]] <- suppressWarnings(
        data_re %>%
          dplyr::reframe(fft_features(!!dplyr::sym(vals_col), phase = fft_phase), .by = key_vars)
      )
    } else{
      results[["fft"]] <- data_re %>%
        dplyr::reframe(fft_features(!!dplyr::sym(vals_col), phase = fft_phase), .by = key_vars)
    }
  }

  #-----------------------
  # User-supplied features
  #-----------------------

  if(!is.null(features)){
    stopifnot(class(features) == "list")
    stopifnot(sapply(features, class) == "function")

    if(is.null(names(features))){
      stop("features must be a named list as calculate_features uses the names to label features produced by each function in the list") # More informative error message than above as this is a bit more specific
    }

    message("Running computations for user-supplied features...\n")
    results[["user"]] <- calc_user(data = data_re, features = features)
  }

  #--------- Feature binding --------

  if(length(results) > 1){
    message("Binding feature dataframes together...\n")
  }

  tmp_all_features <- dplyr::bind_rows(results)

  # Change column names to be consistent with {theftdlc} package

  keep_cols <- c("id", "group", "feature_set", "names", "values")

  if(length(key_vars) > 2){
    tmp_all_features[[key_vars[1]]] <- combine_keys(tmp_all_features, key_vars[-2])
  }

  if(length(key_vars) > 1){
    tmp_all_features <- tmp_all_features %>%
      dplyr::rename(id = dplyr::all_of(key_vars[1]),
                    group = dplyr::all_of(key_vars[2])) %>%
      dplyr::select(dplyr::all_of(keep_cols))
  } else{
    if(key_vars[1] != "id"){
      tmp_all_features <- tmp_all_features %>%
        dplyr::rename(id = dplyr::all_of(key_vars[1]))
    }
  }

  tmp_all_features <- structure(tmp_all_features, class = c("feature_calculations", "data.frame"))
  return(tmp_all_features)
}
