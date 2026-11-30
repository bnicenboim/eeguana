#' Bind eeg_lst objects.
#'
#' Binds eeg_lst and throws a warning if there is a mismatch in the channel information.
#'
#' The ICAs of `eeg_ica_lst` objects are dropped with a warning.
#'
#' @param ... `eeg_lst` objects to combine.
#'
#' @return An `eeg_lst` object.
#' @family tidyverse-like functions
#' @examples
#' \dontrun{
#'
#' # Load multiple subjects, extracting subject IDs from file names.
#' faces_list <- lapply(list.files("./", "vhdr"), read_vhdr)
#' # Bind all the eeg_lsts into a large one:
#' faces <- eeg_bind(faces_list)
#' }
#'
#' @export
eeg_bind <- function(...) {
  eeg_lsts <- list(...)
  # hack to allow that "..." would already be a list
  if (!inherits(eeg_lsts[[1]], "eeg_lst")) {
    eeg_lsts <- list(...)[[1]]
  }

  # Checks:
  iwalk(
    eeg_lsts[seq(2, length(eeg_lsts))],
    ~ if (!identical(channels_tbl(eeg_lsts[[1]]), channels_tbl(.x))) {
      warning("Objects with different channels information, see below\n\n", "File ",
        as.character(as.numeric(.y) + 1), " ... \n",
        paste0(
          utils::capture.output(setdiff(channels_tbl(eeg_lsts[[1]]), channels_tbl(.x))),
          collapse = "\n"
        ),
        "\n\n ... in comparison with file 1 ...\n\n",
        paste0(
          utils::capture.output(setdiff(channels_tbl(.x), channels_tbl(eeg_lsts[[1]]))),
          collapse = "\n"
        ),
        call. = FALSE
      )
    }
  )

  # Binding
  # .id of the new eggbles needs to be adapted

  signal <- map(eeg_lsts, ~ .x$.signal) %>% data.table::rbindlist(idcol = ".sid", fill = TRUE)
  signal[, .id := .GRP, by = .(.sid, .id)][, .sid := NULL]

  data.table::setattr(signal, "class", c("signal_tbl", class(signal)))
  events <- map(eeg_lsts, ~ .x$.events) %>% data.table::rbindlist(idcol = ".sid", fill = TRUE)
  events[, .id := .GRP, by = .(.sid, .id)][, .sid := NULL]
  events <- as_events_tbl(events)

  segments <- map(eeg_lsts, ~ data.table::data.table(.x$.segments)) %>% data.table::rbindlist(idcol = ".sid", fill = TRUE)
  segments[, .id := .GRP, by = .(.sid, .id)][, .sid := NULL]
  new_eeg_lst <- new_eeg_lst(
    .signal = signal, .events = events, .segments = segments
  ) %>%
    validate_eeg_lst()
  if (any(map_lgl(eeg_lsts, inherits, "eeg_ica_lst"))) {
    warning("The ICAs are dropped: `eeg_bind()` returns an eeg_lst.", call. = FALSE)
  }
  message_verbose(say_size(new_eeg_lst))
  new_eeg_lst
}

#' @rdname eeg_bind
#' @export
bind <- eeg_bind


#' Choose samples by the position
#'
#' Choose samples by their ordinal position in the signal table. Grouped eeg_lst object use the ordinal position in the signal table within the group.
#'
#' @param .data An eeg_lst object.
#' @param ... Integer row values.
#' @param .preserve Not in use.
#' @family tidyverse-like functions
#'
#' @export
eeg_slice_signal <- function(.data, ..., .preserve = FALSE) {
  UseMethod("eeg_slice_signal")
}

#' @export
eeg_slice_signal.eeg_lst <- function(.data, ..., .preserve = FALSE) {
  if (.preserve) {
    warning("`.preserve`` is not implemented.")
  }
  slice_signal_eeg_lst(.eeg_lst = .data, ...)
}

#' @rdname eeg_slice_signal
#' @export
slice_signal <- eeg_slice_signal

slice_signal_eeg_lst <- function(.eeg_lst, ...) {
  extended_signal <- extended_signal(.eeg_lst)
  by <- as.character(eeg_group_vars(.eeg_lst))
  if (length(by) != 0) {
    cols_signal <- colnames(.eeg_lst$.signal)
    .eeg_lst$.signal <- extended_signal[extended_signal[, .I[...], by = by]$V1] %>%
      tt_select(tidyselect::all_of(cols_signal))
  } else {
    .eeg_lst$.signal <- .eeg_lst$.signal[list(...)[[1]], ]
  }

  if (nrow(.eeg_lst$.events) > 0) {
    range_s <- .eeg_lst$.signal[, .(.lower = min(.sample), .upper = max(.sample)), by = .id]
    .eeg_lst$.events <- update_events(.eeg_lst$.events, range_s)
  }
  .eeg_lst$.segments <- tidytable::semi_join(.eeg_lst$.segments, .eeg_lst$.signal, by = ".id") %>%
    keep_dt_attrs(.eeg_lst$.segments)
  validate_eeg_lst(.eeg_lst)
}

#' @export
slice_signal.eeg_lst <- eeg_slice_signal.eeg_lst
