#' EEG signal decomposition using Independent Component Analysis (ICA)
#'
#' @description  This function returns an extended `eeg_lst`, `eeg_ica_lst`, with the mixing and unmixing
#' matrix of every recording. It is possible to visualize the topography
#' of the components with [plot_components()]. In order to extract the amplitude of
#' the components with respect to time use [eeg_ica_show()], see examples section. To remove the
#' unwanted components, use [eeg_ica_keep()].
#'
#' @details It is possible to also use a custom function in the `method` argument. The function should return
#'  a list that with `A` (mixing matrix), consistent with the formulation `X = S %*% A`, where X is matrix
#'   of N_samples by N_channels and/or `W` (unmixing matrix), consistent with the formulation `X %*% W = S`.
#' Some packages with other ICA methods or implementations: `steadyICA` and `ica`.
#'
#' @param .data An eeg_lst object
#' @param ... Channels to include in ICA transformation. All the channels by default, but eye channels
#' and reference channels should be removed.
#' @param .method Methods from different packages: [fast_ICA], a wrapper of [fastICA::fastICA], (default), and some more experimental .methods:
#' [fast_ICA2] and [adapt_fast_ICA] adapted from [fICA][fICA::fICA] package. It can also accept a custom function, see details.
#' @param .config Other parameters passed in a list to the ICA method. See the documentation of the relevant .method.
#' @param .ignore Events that should be ignored in the ICA, set to NULL for not using the events table.
#' @param .decim Keep only every `.decim`-th usable sample (after `.ignore` and NAs) of each recording when estimating the ICA. The unmixing
#'   matrix is still applied to every sample afterwards. The ICA treats samples as unordered draws, so
#'   thinning only reduces the sample size; `.decim = 4` on a 512 Hz recording usually gives the same eye
#'   components in a quarter of the time.
#' @family ICA functions
#' @family preprocessing functions
#' @return An eeg_ica_lst object
#'
#' @examples
#' # For demonstration only, since ICA won't converge
#' # Suppressing an important warning:
#' suppressWarnings(data_faces_10_trials %>%
#'   eeg_ica(-EOGH, -EOGV, -M1, -M2, .method = fast_ICA, .config = list(maxit = 10)))
#'
#' ## The example can only bu run, if python is properly configured (see reticulate package help)
#' ## Here a python ICA function is used:
#' \dontrun{
#' library(reticulate)
#' use_condaenv("anaconda3") # use the appropriate environment
#' sk <- import("sklearn.decomposition")
#' py_fica <- function(x) {
#'   x <- as.matrix(x)
#'   ica <- sk$FastICA(whiten = TRUE, random_state = 23L)
#'   X <- scale(x, scale = FALSE) %>%
#'     as.matrix(x)
#'   S <- ica$fit_transform(X)
#'   W <- t(ica$components_)
#'   list(W = W)
#' }
#' data_ica_py <- eeg_ica(data_faces_10_trials, -EOGH, -EOGV, -M1, -M2, .method = py_fica)
#' }
#' @export
eeg_ica <- function(.data,
                    ...,
                    .ignore = .type == "artifact",
                    .method = fast_ICA,
                    .config = list(),
                    .decim = 1L) {
  UseMethod("eeg_ica")
}


#' @export
eeg_ica.eeg_lst <- function(.data,
                            ...,
                            .ignore = .type == "artifact",
                            .method = fast_ICA,
                            .config = list(),
                            .decim = 1L) {
  start_time <- Sys.time()
  if (!is.numeric(.decim) || length(.decim) != 1 || !is.finite(.decim) || .decim < 1 ||
      .decim != round(.decim) || .decim > .Machine$integer.max) {
    stop("`.decim` must be a whole number of 1 or more.")
  }
  .decim <- as.integer(.decim)

  ## if(unique(.data$segment$.recording) %>% length() != 1 && !".recording" %in% group_vars(.data)) {
  ##     warning("It seems that there is more than one recording. It may be appropriate to do 'data %>% group_by(recording)' before applying 'eeg_ica()' ")
  ## }

  ## https://www.martinos.org/mne/stable/auto_tutorials/plot_artifacts_correction_ica.html
  ## https://martinos.org/mne/dev/auto_tutorials/plot_ica_from_raw.html
  ## http://www.fieldtriptoolbox.org/example/use_independent_component_analysis_ica_to_remove_eog_artifacts/
  ## .method = rlang::quo(fICA::adapt_fICA) # for testing
  ## .ignore = rlang::quo(.type == "artifact") # for testing
  .method <- rlang::enquo(.method)
  dots <- rlang::enquos(...)
  .ignore <- rlang::enquo(.ignore)

  if (!rlang::quo_is_null(.ignore)) {
    signal_raw <- eeg_events_to_NA(
      x = .data,
      !!.ignore,
      .n_chs = NULL,
      .entire_seg = FALSE,
      .drop_events = FALSE
    ) %>% .$.signal
  } else {
    signal_raw <- .data$.signal
  }
  signal_raw <- signal_raw %>%
    tt_select(.id, tidyselect::all_of(channel_names(.data)))
  ## remove more if dots are used BUT keep id!!
  if (!rlang::is_empty(dots)) {
    chs <- sel_ch(signal_raw, !!!dots)
    signal_raw <- tt_select(signal_raw, tidyselect::all_of(c(".id", chs)))
  }

  ## creates a DT with length length(signal_tbl) where the grouping var is repeated,
  ## This is used to split the signal_tbl, in case that there are many recordings together
  total <- nrow(signal_raw)
  signal_raw <- signal_raw[stats::complete.cases(signal_raw), ][
    data.table::as.data.table(.data$.segments)
    [, .(.id, .recording)],
    on = ".id",
    nomatch = 0
  ][, .id := NULL][]
  used <- nrow(signal_raw)

  # TODO maybe it can be done inside data.table?
  signal_raw <- split(signal_raw, by = ".recording", keep.by = FALSE)
  ## a factor .recording keeps an empty table for a level without samples
  signal_raw <- signal_raw[map_lgl(signal_raw, ~ nrow(.x) > 0)]
  no_samples <- setdiff(recording_name(unique(.data$.segments$.recording)), names(signal_raw))
  if (length(no_samples) > 0) {
    stop("No complete samples in recording(s): ", toString(no_samples),
      ". Remove them with `eeg_filter()`, or check the channels with NA and `.ignore`.",
      call. = FALSE
    )
  }

  method_label <- rlang::as_label(.method)
  message_verbose(paste0("# ICA is being done using ", method_label, "..."))
  if (total > used) {
    message_verbose("# ", round(used / total, 2) * 100, "% of the samples will be used.")
  }
  if (.decim > 1) {
    message_verbose("# One sample in every ", .decim, " is used to estimate the ICA.")
  }
  data_out <- function(x) {
    out <- list()
    if (is.null(x$W)) {
      out$mixing_matrix <- x$A
      out$unmixing_matrix <- MASS::ginv(x$A)
    } else if (is.null(x$A)) {
      out$mixing_matrix <- MASS::ginv(x$W)
      out$unmixing_matrix <- x$W
    } else {
      out$unmixing_matrix <- x$W
      out$mixing_matrix <- x$A
    }
    out
  }

  ICA_fun <- function(x) {
    ## the method needs to be evaluated in the package env,
    ## and the parameters are passed in alist with do.call
    do.call(rlang::eval_tidy(.method), c(list(x), .config)) %>% data_out()
  }

  l_ica <- lapply(signal_raw, function(x) {
    ica <- ICA_fun(x[seq(1L, nrow(x), by = .decim), ])
    # A:
    colnames(ica$mixing_matrix) <- colnames(x)
    rownames(ica$mixing_matrix) <- paste0("ICA", seq_len(nrow(ica$mixing_matrix)))
    # W
    rownames(ica$unmixing_matrix) <- colnames(x)
    colnames(ica$unmixing_matrix) <- paste0("ICA", seq_len(ncol(ica$unmixing_matrix)))
    ica
  })
  .data$.ica <- l_ica

  end_time <- Sys.time()
  timing <- end_time - start_time
  message_verbose(paste0("# ICA took ", round(timing[[1]], 2), " ", attributes(timing)$units))
  as_eeg_ica_lst(.data)
}
#' Add independent components (or sources) to the signal table for visualization.
#'
#' @param .data An eeg_ica_lst object
#' @param ... Components to extract from the mixing matrix of the ICA transformation.
#' @family ICA functions
#' @examples
#'
#' # For demonstration only, since ICA won't converge
#' library(ggplot2)
#' # Suppressing an important warning:
#' suppressWarnings(data_faces_10_trials %>%
#'   eeg_ica(-EOGH, -EOGV, -M1, -M2, .method = fast_ICA, .config = list(maxit = 10))) %>%
#'   eeg_ica_show(ICA1) %>%
#'   plot()
#' @export
eeg_ica_show <- function(.data, ...) {
  UseMethod("eeg_ica_show")
}

#' @export
eeg_ica_show.eeg_ica_lst <- function(.data, ...) {
  validate_eeg_ica_lst(.data)
  dots <- rlang::enquos(...)
  comp_sel <- tidyselect::vars_select(component_names(.data), !!!dots)
  chs <- channel_ica_names(.data)
  rows <- recording_rows(.data)
  comps <- matrix(NA_real_, nrow(.data$.signal), length(comp_sel),
    dimnames = list(NULL, unname(comp_sel))
  )
  for (rec in names(rows)) {
    i <- rows[[rec]]
    X <- scale(as.matrix(.data$.signal[i, chs, with = FALSE]), scale = FALSE)
    ## 10 times larger, so that the components can be plotted alongside the
    ## channels
    comps[i, ] <- X %*% .data$.ica[[rec]]$unmixing_matrix[, comp_sel, drop = FALSE] * 10
  }
  ica_c <- data.table::as.data.table(comps)[, lapply(.SD, component_dbl)]
  signal_class <- class(.data$.signal)
  .data$.signal <- cbind(.data$.signal, ica_c)
  class(.data$.signal) <- signal_class
  validate_eeg_lst(.data)
}

## stops if .ica no longer matches the recordings and the channels of the data;
## `channels = FALSE` is for the functions that do not use the matrices
validate_eeg_ica_lst <- function(x, channels = TRUE) {
  no_ica <- setdiff(recording_name(unique(x$.segments$.recording)), names(x$.ica))
  if (length(no_ica) > 0) {
    stop("Recording(s) without an ICA: ", toString(no_ica),
      ". Was `.recording` changed after `eeg_ica()`?",
      call. = FALSE
    )
  }
  no_chs <- setdiff(channel_ica_names(x), channel_names(x))
  if (channels && length(no_chs) > 0) {
    stop("Channel(s) of the ICA that are not in the data: ", toString(no_chs),
      ". Were they renamed or removed after `eeg_ica()`?",
      call. = FALSE
    )
  }
  invisible(x)
}

## the name of a recording in .ica; paste() turns NA into "NA", as split() does
recording_name <- function(rec) paste(rec)

## rows of the signal table of each recording, named as .ica is
recording_rows <- function(.data) {
  recs <- .data$.segments$.recording[match(.data$.signal$.id, .data$.segments$.id)]
  split(seq_along(recs), recording_name(recs))
}

## the segments of the recording with that name; `.recording == NA` matches
## nothing
filter_recording <- function(.data, rec) {
  ids <- .data$.segments$.id[recording_name(.data$.segments$.recording) == rec]
  eeg_filter(.data, .id %in% !!ids)
}

#' Select independent components (or sources) to keep.
#'
#' This function will transform the channels according to the independent components that are kept or removed.
#'
#' @param .data An eeg_ica_lst object
#' @param ... Components to keep from the mixing matrix of the ICA transformation. See [dplyr::select] and [tidyselect::select_helpers] for details.
#' @family preprocessing functions
#' @family ICA functions
#'
#' @examples
#' # For demonstration only, since ICA won't converge
#' # Suppressing an important warning:
#' suppressWarnings(data_faces_10_trials %>%
#'   eeg_ica(-EOGH, -EOGV, -M1, -M2, .method = fast_ICA, .config = list(maxit = 10))) %>%
#'   eeg_ica_keep(-ICA1)
#' @export
eeg_ica_keep <- function(.data, ...) {
  UseMethod("eeg_ica_keep")
}

#' @export
eeg_ica_keep.eeg_ica_lst <- function(.data, ...) {
  validate_eeg_ica_lst(.data)
  dots <- rlang::enquos(...)
  if (all(unique(names(dots)) != "")) {
    ## in case recording1 = ICA1, ... syntax is used
    comp_sel <- lapply(dots, function(dot) {
      tidyselect::vars_select(component_names(.data), !!dot)
    })
    # names and order
    comp_sel <- imap(.data$.ica, ~ {
      if (.y %in% names(comp_sel)) {
        comp_sel[[.y]]
      } else {
        # all
        comp_sel <- colnames(.x$unmixing_matrix)
        names(comp_sel) <- comp_sel
        comp_sel
      }
    })
  } else {
    comp_sel <- imap(.data$.ica, ~ {
      tidyselect::vars_select(component_names(.data), !!!dots)
    })
  }

  .data$.ica <- map2(comp_sel, .data$.ica, function(sel, ica) {
    list(
      unmixing_matrix = ica$unmixing_matrix[, sel, drop = FALSE],
      mixing_matrix = ica$mixing_matrix[sel, , drop = FALSE]
    )
  })
  chs <- colnames(.data$.ica[[1]]$mixing_matrix)

  rows <- recording_rows(.data)
  .data$.signal <- data.table::copy(.data$.signal)
  chs_tbl <- channels_tbl(.data$.signal)
  for (rec in names(rows)) {
    i <- rows[[rec]]
    ica <- .data$.ica[[rec]]
    X <- scale(as.matrix(.data$.signal[i, chs, with = FALSE]), scale = FALSE)
    proj <- tcrossprod(ica$unmixing_matrix, t(ica$mixing_matrix))
    back <- scale(tcrossprod(X, t(proj)), center = -1 * attr(X, "scaled:center"), scale = FALSE)
    ## each recording goes back to its own rows
    for (ch in chs) {
      data.table::set(.data$.signal, i = i, j = ch, value = back[, ch])
    }
  }
  channels_tbl(.data$.signal) <- chs_tbl
  validate_eeg_lst(.data)
}

#' Transforms an object to a eeg_lst
#'
#' @param .data An `eeg_ica_lst` and experimentally an MNE raw signal using [reticulate::reticulate].
#' @param ... Not in use.
#'
#' @export
as_eeg_lst <- function(.data, ...) {
  UseMethod("as_eeg_lst")
}


#' @export
as_eeg_lst.eeg_ica_lst <- function(.data, ...) {
  eeg_lst(signal_tbl = .data$.signal, events_tbl = .data$.events, segments_tbl = .data$.segments)
}
#' @export
as_eeg_lst.eeg_lst <- function(.data, ...) {
  if (!data.table::is.data.table(.data$.segments)) {
    .data$.segments <- data.table::as.data.table(.data$.segments)
  }
  # fix the classes from old versions
  .data <- .data %>% eeg_mutate(across_ch( ~  `class<-`(.x,  c("channel_dbl", "numeric") )))
  .data <- .data %>% eeg_mutate(.sample = `class<-`(.sample,c("sample_int", "integer")) )
  class(.data$.events$.initial) <- c("sample_int", "integer")
  class(.data$.events$.final) <- c("sample_int", "integer")
  
  validate_eeg_lst(.data)
}
