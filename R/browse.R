#' Browse the signal or the ICA components interactively
#'
#' `eeg_browse()` opens a Shiny app to look through the data. For an
#' `eeg_lst`, it shows the signal of the channels and, on request, the
#' topography of the window, and segments can be selected, for example the
#' ones to remove. For
#' an `eeg_ica_lst`, created with [eeg_ica()], it shows
#' the activations of the components, together with the EOG channels or any
#' other channels, and the topography of each component, labeled with the
#' proportion of the variance of the channels it explains (see
#' [eeg_ica_var_tbl()]) and its correlation with the EOG channels (see
#' [eeg_ica_cor_tbl()]), and components can be selected, for example the ones
#' to remove.
#'
#' The window can be placed around events and moved from one event to the
#' next, or it can be moved through the recording. For an `eeg_lst`, the app
#' opens moving through the recording, and for an `eeg_ica_lst`, around events,
#' when there are any. The window goes on from one segment
#' into the next, and each segment is shown in its own column. Through the
#' recording, the start of the window is set relative to the time zero of its
#' segment, or with a slider over the whole recording, with the segments one
#' after the other; the window starts where it is asked, and near the end it
#' stops with the recording. With several
#' recordings, the buttons "Previous recording" and "Next recording", or the
#' field, change the recording shown, whose name is in the title. The events are chosen by
#' their type or their description: the ones that are equal to some values,
#' start with, end with, or contain some text, or match a regular expression.
#' For example, the descriptions that start with "peak" are the blinks found
#' with [eeg_artif_peak()]. The limits of the window can be set in samples,
#' milliseconds, or seconds. The left and right arrow keys move to the previous
#' and next window, and the up and down arrow keys zoom the amplitudes in and
#' out.
#'
#' The amplitudes are shown in units of their typical standard deviation: the
#' median, over stretches of one second of the whole recording, of their
#' standard deviations, each estimated with the median absolute deviation
#' (MAD, see [stats::mad()]), which blinks and other large events barely
#' change. So a window with a blink and one without are drawn at the same
#' scale, and slow drifts do not flatten the traces. By default, all the
#' channels share one scale, and all the components another, so their sizes
#' can be compared; each trace can also be drawn at its own scale, which makes
#' the small ones visible. Large amplitudes go on into the rows of the traces
#' around them, unless the option to cut the traces at the edges of their rows
#' is on.
#'
#' The app needs the packages shiny and bslib.
#'
#' @section Selecting segments of an `eeg_lst`:
#' Clicking a segment on the signal selects it, and clicking it again
#' deselects it; the S key and the "Select segment" button do the same for the segment
#' of the event, or for the first segment shown. Selected segments are tinted
#' red. "Done" closes the app and returns the `.id` of the selected segments;
#' closing the window returns them as well. What to do with them is up to
#' [eeg_filter()]: keeping only them, or removing them. Only segmented data
#' can be selected: when each recording is a single segment, as before
#' [eeg_segment()], the app is only for browsing, and returns `NULL`.
#'
#' The topography is in a sidebar on the right, closed at first, and it is
#' computed only while it is open. It shows the mean of each channel over the
#' part of the window in each segment, one head per segment; a box shows one
#' head for all the segments of the window, their mean, instead. It needs the
#' positions of the electrodes, see [channels_tbl()].
#'
#' @section Selecting ICA components:
#' Clicking a topography selects the component, and clicking it again
#' deselects it. "Done" closes the app and returns the selected components;
#' closing the window returns them as well. What to do with them is up to
#' [eeg_ica_keep()]: keeping only them, or removing them.
#'
#' The EOG channels are filtered before they are correlated with the
#' components, because slow drifts and offsets can hide how closely they
#' follow a component. In the intro vignette, the blink component correlates
#' 0.31 with the unfiltered VEOG and 0.91 with the filtered one. The filter
#' only affects the correlations: the channels are shown unfiltered.
#'
#' @param .data An `eeg_lst`, or an `eeg_ica_lst` created with [eeg_ica()].
#' @param ... For an `eeg_lst`, the channels shown when the app opens, all of
#'   them by default. Not used for an `eeg_ica_lst`.
#' @param .eog Names of the EOG channels, used for the correlations and shown
#'   under the components when the app opens. By default, the channels whose
#'   names start or end with "eog", ignoring case.
#' @param .eog_freq Cutoff frequencies in Hz of the filter applied to the EOG
#'   channels before correlating them with the components: a band-pass filter
#'   from 0.1 to 30 Hz by default. With `NA` as the first value, it is only a
#'   low-pass filter, and with `NA` as the second, only a high-pass filter.
#'   `NULL` does not filter. It can also be changed in the app.
#' @param .n_components Number of components shown when the app opens, in the
#'   order of the variance they explain.
#' @param .negative_up Whether negative amplitudes are drawn up, as is usual in
#'   some EEG traditions. By default, the value of the option
#'   `eeguana.negative_up`, which is `FALSE`, positive up. It can also be
#'   changed in the app.
#' @param .viewer Where the app opens, see [shiny::viewer]. By default, in the
#'   browser.
#' @family ICA functions
#' @family plotting functions
#'
#' @return For an `eeg_lst`, invisibly, the `.id` of the segments selected. A
#'   message lists them, and shows the calls to [eeg_filter()] that keep only
#'   them or remove them. When each recording is a single segment, `NULL`,
#'   invisibly, and no message.
#'
#'   For an `eeg_ica_lst`, invisibly, a list with one element per recording,
#'   holding the names of the components selected. A message lists them, and
#'   shows the calls to [eeg_ica_keep()] that keep only them or remove them.
#' @examples
#' if (interactive()) {
#'   ## select the segments to remove
#'   segs <- eeg_segment(data_faces_10_trials, .description %in% c("s70", "s71"),
#'     .lim = c(-.2, .5)
#'   )
#'   to_remove <- eeg_browse(segs)
#'   clean <- eeg_filter(segs, !.id %in% to_remove)
#'
#'   ## select the components to remove
#'   ica <- eeg_ica(data_faces_10_trials, -EOGH, -EOGV, -M1, -M2,
#'     .method = fast_ICA
#'   )
#'   to_remove <- eeg_browse(ica)
#'   clean <- eeg_ica_keep(ica, -tidyselect::all_of(to_remove[[1]]))
#' }
#' @export
eeg_browse <- function(.data, ...) {
  UseMethod("eeg_browse")
}

#' @rdname eeg_browse
#' @export
eeg_browse.eeg_lst <- function(.data, ..., .negative_up = getOption("eeguana.negative_up", FALSE),
                               .viewer = NULL) {
  ## the value of .data is already evaluated by UseMethod(), its expression is not
  name <- rlang::as_label(substitute(.data))
  app <- browse_app(.data,
    .kind = "eeg", .channels = unname(sel_ch(.data, ...)), .negative_up = .negative_up
  )
  selected <- run_browse_app(app, .viewer)
  if (!is.null(selected)) message(segment_selection_message(name, selected))
  invisible(selected)
}

#' @rdname eeg_browse
#' @export
eeg_browse.eeg_ica_lst <- function(.data, ..., .eog = NULL, .eog_freq = c(.1, 30),
                                   .n_components = 16,
                                   .negative_up = getOption("eeguana.negative_up", FALSE),
                                   .viewer = NULL) {
  ## the value of .data is already evaluated by UseMethod(), its expression is not
  name <- rlang::as_label(substitute(.data))
  app <- browse_app(.data,
    .kind = "ica", .eog = .eog, .eog_freq = .eog_freq, .n_components = .n_components,
    .negative_up = .negative_up
  )
  selected <- run_browse_app(app, .viewer)
  message(ica_selection_message(name, selected))
  invisible(selected)
}

#' Runs the app until "Done" is clicked or the window is closed
#' @noRd
run_browse_app <- function(app, viewer) {
  rlang::check_installed(c("shiny", "bslib"), reason = "to use `eeg_browse()`.")
  if (is.null(viewer)) viewer <- shiny::browserViewer()
  shiny::runGadget(app, viewer = viewer, stopOnCancel = FALSE)
}

#' The Shiny app behind eeg_browse(), separate so that it can be tested. With
#' `.kind = "eeg"` it shows `.channels` and selects segments; with `.kind =
#' "ica"`, it shows the components and selects them
#' @noRd
browse_app <- function(data, .kind = c("eeg", "ica"), .channels = NULL, .eog = NULL,
                       .eog_freq = c(.1, 30), .n_components = 16, .negative_up = FALSE) {
  cfg <- browse_settings(data, .kind, .channels, .eog, .eog_freq, .n_components, .negative_up)
  shiny::shinyApp(browse_ui(cfg), browse_server(cfg, data))
}

#' What the app is set up with, from the arguments of eeg_browse(), checked
#' @noRd
browse_settings <- function(data, .kind = c("eeg", "ica"), .channels = NULL, .eog = NULL,
                            .eog_freq = c(.1, 30), .n_components = 16, .negative_up = FALSE) {
  .kind <- match.arg(.kind)
  is_ica <- .kind == "ica"
  if (is_ica && !inherits(data, "eeg_ica_lst")) {
    stop("`data` must be an eeg_ica_lst, created with `eeg_ica()`.", call. = FALSE)
  }
  if (is_ica) validate_eeg_ica_lst(data)
  if (!inherits(data, "eeg_lst")) {
    stop("`data` must be an eeg_lst.", call. = FALSE)
  }
  if (!is.null(.eog_freq) &&
    (length(.eog_freq) != 2 || !(is.numeric(.eog_freq) || all(is.na(.eog_freq))))) {
    stop("`.eog_freq` must be NULL or two cutoff frequencies, one of them can be NA.", call. = FALSE)
  }
  if (is.null(.eog)) {
    .eog <- grep("(^eog)|(eog$)", channel_names(data), ignore.case = TRUE, value = TRUE)
  } else if (!all(.eog %in% channel_names(data))) {
    stop("Channels not found: ", toString(setdiff(.eog, channel_names(data))), call. = FALSE)
  }
  recs <- if (is_ica) names(data$.ica) else recording_name(unique(data$.segments$.recording))
  srate <- sampling_rate(data)
  list(
    is_ica = is_ica,
    recs = recs,
    eog = .eog,
    eog_freq = .eog_freq,
    n_components = .n_components,
    all_channels = channel_names(data),
    channels = .channels %||% if (is_ica) .eog else channel_names(data),
    segment_ids = data$.segments$.id,
    ## segments can be selected only when there is more than one per recording
    can_select_segments = !is_ica && nrow(data$.segments) > length(recs),
    srate = srate,
    ## the window starts as 2 s on each side of the events, or the first 4 s
    default_from = -2 * srate,
    default_to = 2 * srate,
    default_length = 4 * srate,
    negative_up = isTRUE(.negative_up),
    amp_unit = channel_unit_label(data)
  )
}

#' The unit of the channels, when they all share one, as it is shown: "\u00b5V"
#' for microvolts; NULL when it is not known
#' @noRd
channel_unit_label <- function(data) {
  unit <- unique(channels_tbl(data)$unit)
  if (length(unit) != 1 || is.na(unit) || unit %in% c("", "?")) {
    return(NULL)
  }
  if (tolower(unit) %in% c("microvolt", "microvolts", "\u00b5v", "\u03bcv", "uv")) "\u00b5V" else unit
}

# The user interface ============================================================

browse_ui <- function(cfg) {
  panels <- list(
    browse_window_panel(cfg),
    if (cfg$can_select_segments) browse_segments_panel(),
    if (cfg$is_ica) browse_components_panel(cfg),
    if (cfg$is_ica) browse_eog_panel(cfg),
    browse_display_panel(cfg)
  )
  bslib::page_sidebar(
    title = shiny::div(
      class = "d-flex w-100 align-items-center gap-3",
      shiny::span(if (cfg$is_ica) "ICA components" else "EEG signal"),
      shiny::span(class = "fw-semibold", shiny::textOutput("recording_name", inline = TRUE)),
      shiny::span(class = "text-muted small text-truncate", shiny::textOutput("where", inline = TRUE)),
      shiny::actionButton("done", "Done", class = "btn-primary ms-auto")
    ),
    shiny::tags$script(shiny::HTML(browse_keys_js)),
    shiny::tags$style(shiny::HTML(browse_css)),
    sidebar = bslib::sidebar(
      width = 360,
      if (length(cfg$recs) > 1) browse_recordings_ui(cfg$recs),
      do.call(bslib::accordion, c(list(multiple = TRUE), Filter(Negate(is.null), panels)))
    ),
    if (cfg$is_ica) browse_ica_cards(cfg) else browse_eeg_cards(cfg)
  )
}

## the inputs of a row share its width, unless they are wide
browse_row <- function(...) shiny::div(class = "d-flex gap-2 browse-row", ...)
browse_wide <- function(...) shiny::div(style = "flex: 3 1 0;", ...)
browse_units <- c("s" = "s", "ms" = "ms", "samples" = "samples")
## each item of a field with several values has an "x" that removes it
browse_selectize <- function(placeholder = NULL) {
  c(list(plugins = list("remove_button")), if (!is.null(placeholder)) list(placeholder = placeholder))
}

browse_recordings_ui <- function(recs) {
  shiny::div(
    shiny::selectInput("recording", "Recording", recs),
    browse_row(
      shiny::actionButton("prev_recording", "\u2190 Previous recording", class = "btn-sm"),
      shiny::actionButton("next_recording", "Next recording \u2192", class = "btn-sm")
    )
  )
}

browse_window_panel <- function(cfg) {
  matches <- c(
    "is one of" = "exact", "starts with" = "starts", "ends with" = "ends",
    "contains" = "contains", "matches the regex" = "regex"
  )
  bslib::accordion_panel(
    "Window",
    shiny::radioButtons("mode", NULL,
      c("Around events" = "events", "Through the recording" = "continuous"),
      selected = if (cfg$is_ica) "events" else "continuous", inline = TRUE
    ),
    shiny::conditionalPanel(
      "input.mode == 'events'",
      browse_row(
        shiny::selectInput("event_field", "Events whose",
          c("description" = ".description", "type" = ".type")
        ),
        shiny::selectInput("event_match", "", matches)
      ),
      shiny::conditionalPanel(
        "input.event_match == 'exact'",
        shiny::selectizeInput("event_values", NULL, NULL,
          multiple = TRUE, options = browse_selectize("Choose from the events of the recording")
        )
      ),
      shiny::conditionalPanel(
        "input.event_match != 'exact'",
        shiny::textInput("event_pattern", NULL, placeholder = "text to match")
      ),
      shiny::div(class = "small text-muted mb-2 browse-wrap", shiny::textOutput("n_events")),
      browse_row(
        shiny::numericInput("from", tip_label("From", "Where the window starts, relative to the onset of the event."), -2),
        shiny::numericInput("to", tip_label("To", "Where the window ends, relative to the onset of the event."), 2),
        shiny::selectInput("unit", "Unit", browse_units)
      ),
      browse_row(
        browse_wide(shiny::sliderInput("event_slider", "Event", min = 1, max = 1, value = 1, step = 1, ticks = FALSE)),
        shiny::numericInput("event_i", "Number", 1, min = 1, max = 1, step = 1)
      )
    ),
    shiny::conditionalPanel(
      "input.mode == 'continuous'",
      shiny::selectInput("segment", tip_label(
        "Segment (.id)",
        "The segment where the window starts, by its .id in the segments table. After
        eeg_segment(), each epoch is one segment."
      ), NULL),
      browse_row(
        shiny::numericInput("start", tip_label(
          "Start",
          "Where the window starts, relative to the time zero of its segment: the event it was
          segmented around, or the beginning of an unsegmented recording."
        ), 0, updateOn = "blur"),
        shiny::numericInput("length", tip_label(
          "Length",
          "How long the window is. When it is longer than what is left of the segment, it
          continues into the next segments, and each segment is shown in its own column."
        ), 4, min = 0, updateOn = "blur"),
        shiny::selectInput("unit_continuous", "Unit", browse_units)
      ),
      shiny::sliderInput("position_slider", tip_label(
        "Position in the recording",
        "Where the window starts, counting the samples of all the segments of the recording one
        after the other, from the beginning of the first one."
      ), min = 0, max = 1, value = 0, ticks = FALSE)
    ),
    browse_row(
      shiny::actionButton("prev", "\u2190 Previous"),
      shiny::actionButton("next", "Next \u2192")
    ),
    shiny::div(
      class = "d-flex gap-2 align-items-center mt-2",
      shiny::span("Amplitude"),
      shiny::actionButton("zoom_out", "\u2212", class = "btn-sm"),
      shiny::actionButton("zoom_in", "+", class = "btn-sm"),
      shiny::span("\u00d7"),
      shiny::div(
        class = "browse-zoom",
        shiny::numericInput("zoom", NULL, 1, min = 1 / 64, max = 64, step = .1, width = "90px")
      )
    ),
    shiny::div(
      class = "small text-muted mt-2",
      paste0(
        "Keys: \u2190 \u2192 previous and next window; \u2191 \u2193 zoom the amplitudes in and out",
        if (cfg$can_select_segments) "; the S key selects or deselects the segment of the event, or the first one shown",
        "."
      )
    )
  )
}

browse_segments_panel <- function() {
  bslib::accordion_panel(
    "Segments",
    shiny::actionButton("select_segment", "Select segment", class = "btn-sm mb-2"),
    shiny::selectizeInput("selected_segments", "Selected segments (.id)", NULL,
      multiple = TRUE, options = browse_selectize()
    ),
    shiny::div(
      class = "small text-muted",
      "Click a segment on the signal to select or deselect it. The S key and the button do it
      for the segment of the event, or the first one shown."
    )
  )
}

browse_components_panel <- function(cfg) {
  bslib::accordion_panel(
    "Components",
    shiny::radioButtons("order", "Order by",
      c("Variance explained" = "var", "Correlation with EOG" = "cor"),
      inline = TRUE
    ),
    shiny::numericInput("n_components", "Show the first", cfg$n_components, min = 1, step = 1),
    shiny::selectizeInput("components", "Components shown", NULL,
      multiple = TRUE, options = browse_selectize()
    ),
    shiny::selectizeInput("selected", "Selected components", NULL,
      multiple = TRUE, options = browse_selectize()
    )
  )
}

browse_eog_panel <- function(cfg) {
  freq <- cfg$eog_freq
  bslib::accordion_panel(
    "EOG correlations",
    shiny::checkboxInput("eog_filter", "Filter the EOG channels before correlating them", !is.null(freq)),
    shiny::conditionalPanel(
      "input.eog_filter",
      browse_row(
        shiny::numericInput("eog_low", "High-pass (Hz)", if (!is.null(freq)) freq[1] else NA, min = 0),
        shiny::numericInput("eog_high", "Low-pass (Hz)", if (!is.null(freq)) freq[2] else NA, min = 0)
      ),
      shiny::div(class = "small text-muted", "Leave one empty to filter only on the other side.")
    )
  )
}

browse_display_panel <- function(cfg) {
  bslib::accordion_panel(
    "Display",
    shiny::selectizeInput("channels", "Channels shown", cfg$all_channels,
      selected = cfg$channels, multiple = TRUE, options = browse_selectize()
    ),
    shiny::radioButtons("polarity", "Polarity",
      c("Positive up" = "up", "Negative up" = "down"),
      selected = if (cfg$negative_up) "down" else "up", inline = TRUE
    ),
    shiny::radioButtons("scale", "Amplitude scale",
      if (cfg$is_ica) {
        c(
          "Shared: one for the components, one for the channels" = "shared",
          "Separate: each trace has its own" = "each"
        )
      } else {
        c("Shared by all the channels" = "shared", "Separate: each channel has its own" = "each")
      }
    ),
    shiny::div(
      class = "small text-muted mb-3",
      if (cfg$is_ica) {
        "Shared: a larger component looks larger, so the components can be compared
        with each other, and so can the channels."
      } else {
        "Shared: a larger signal looks larger, so the channels can be compared."
      },
      "Separate: each trace is scaled to its own typical size, so even small ones are
      visible. The typical size of a trace is its typical SD: the median, over stretches of
      1 s of the whole recording, of its SD estimated with the MAD, which blinks and other
      large events barely change. So the scale is the same in every window."
    ),
    shiny::checkboxInput("cut", tip_label(
      "Cut the traces at the edges of their rows",
      "Large amplitudes go on into the rows around them. With this, what goes beyond the row of
      a trace is not drawn, so the traces do not overlap."
    ), FALSE),
    if (cfg$is_ica) shiny::checkboxInput("electrodes", "Electrode labels on the topographies", FALSE)
  )
}

browse_traces_card <- function(cfg) {
  bslib::card(
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex justify-content-between gap-2",
      if (cfg$is_ica) "Activations" else "Signal",
      shiny::span(class = "small text-muted", shiny::textOutput("scale_text", inline = TRUE))
    ),
    bslib::card_body(
      class = "browse-scroll",
      shiny::plotOutput("activations", height = "100%", click = if (cfg$can_select_segments) "trace_click")
    )
  )
}

## the topographies of the components, next to their activations
browse_ica_cards <- function(cfg) {
  bslib::layout_columns(
    col_widths = c(7, 5),
    browse_traces_card(cfg),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Topographies: click one to select it"),
      bslib::card_body(
        class = "browse-scroll",
        shiny::plotOutput("topographies", height = "100%", click = "topo_click")
      )
    )
  )
}

## the topography of the signal is in a sidebar on the right, closed at first;
## while it is closed, it is not computed
browse_eeg_cards <- function(cfg) {
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = tip_label(
        "Topography",
        "The mean of each channel over the part of the window in each segment. Only the
        channels with positions are used."
      ),
      position = "right", open = FALSE, width = 420,
      if (cfg$can_select_segments) {
        shiny::checkboxInput("topo_average", "One head for all the segments shown, their mean", FALSE)
      },
      shiny::checkboxInput("electrodes", "Electrode labels", FALSE),
      shiny::plotOutput("topographies", height = "auto")
    ),
    browse_traces_card(cfg)
  )
}

# The server ====================================================================

#' The server of the app, made of one part for each thing it does. The names
#' bound here are the ones the tests read with shiny::testServer().
#' @noRd
browse_server <- function(cfg, data) {
  function(input, output, session) {
    recording <- serve_recordings(input, output, session, cfg, data)
    current_rec <- recording$current
    prep <- recording$prep

    events <- serve_events(input, output, session, prep)
    selected_events <- events$selected
    event_i <- events$i

    fields <- sync_fields(input)
    sent <- fields$sent

    win <- serve_window(input, session, cfg, prep, events, fields)
    continuous <- win$continuous
    window <- win$window

    zooming <- serve_zoom(input, session)
    zoom <- zooming$zoom

    comps <- serve_components(input, session, cfg, prep)
    components <- comps$components
    summaries <- comps$summaries

    selection <- serve_selection(input, session, cfg, prep, window)
    marks <- selection$marks
    selected_segments <- selection$segments
    result <- selection$result

    plots <- serve_plots(input, output, session, cfg, prep, win, comps, zoom, selection)
    n_heads <- plots$n_heads

    serve_keys(input, cfg, win$move, zooming$step, selection$toggle_segment)

    ## Closing the window returns the selection too. After "Done", the session
    ## can end when the app is no longer running, and stopping again then would
    ## stop the next app of the R session as soon as it opens.
    done <- FALSE
    shiny::observeEvent(input$done, {
      done <<- TRUE
      shiny::stopApp(result())
    })
    session$onSessionEnded(function() if (!done) shiny::stopApp(shiny::isolate(result())))
  }
}

#' The recording shown, chosen in the field or with the buttons, and what the
#' app needs from it, computed once, the first time it is shown
#' @noRd
serve_recordings <- function(input, output, session, cfg, data) {
  recs <- cfg$recs
  current <- shiny::reactiveVal(recs[1])
  shiny::observeEvent(input$recording, {
    shiny::req(input$recording %in% recs)
    current(input$recording)
  })
  step <- function(step) {
    i <- match(current(), recs)
    current(recs[min(max(1, i + step), length(recs))])
  }
  shiny::observeEvent(input$prev_recording, step(-1))
  shiny::observeEvent(input$next_recording, step(1))
  shiny::observe({
    rec <- current()
    if (!identical(shiny::isolate(input$recording), rec)) {
      shiny::updateSelectInput(session, "recording", selected = rec)
    }
    shiny::updateActionButton(session, "prev_recording", disabled = rec == recs[1])
    shiny::updateActionButton(session, "next_recording", disabled = rec == recs[length(recs)])
  })
  output$recording_name <- shiny::renderText(current())

  cache <- new.env(parent = emptyenv())
  prep <- shiny::reactive({
    rec <- current()
    if (is.null(cache[[rec]])) {
      shiny::withProgress(
        message = paste0("Preparing ", rec, "..."),
        cache[[rec]] <- if (cfg$is_ica) browse_ica_prep(data, rec) else browse_eeg_prep(data, rec)
      )
    }
    cache[[rec]]
  })
  list(current = current, prep = prep)
}

#' The events the window is placed around: the ones that match the fields,
#' and the number of the one shown, kept between 1 and the number of events
#' @noRd
serve_events <- function(input, output, session, prep) {
  shiny::observeEvent(list(prep(), input$event_field), {
    p <- prep()
    field <- input$event_field %||% ".description"
    shiny::updateSelectizeInput(session, "event_values",
      choices = event_choices(p$events, field),
      selected = default_events(p$events, field)
    )
  })

  selected <- shiny::reactive({
    p <- prep()
    shiny::req(input$event_field, input$event_match)
    if (input$event_match == "exact") {
      shiny::validate(shiny::need(length(input$event_values) > 0, "Choose the events to browse."))
    } else {
      shiny::validate(shiny::need(
        nzchar(input$event_pattern %||% ""), "Write the text the events should match."
      ))
    }
    ev <- tryCatch(
      suppressWarnings(match_events(p$events, input$event_field, input$event_match,
        values = input$event_values, pattern = input$event_pattern
      )),
      error = function(e) e
    )
    if (inherits(ev, "error")) {
      shiny::validate(paste("Invalid regular expression:", conditionMessage(ev)))
    }
    shiny::validate(shiny::need(nrow(ev) > 0, "No events match."))
    ev
  })
  ## what the text matched; the values chosen are already in their field
  output$n_events <- shiny::renderText({
    ev <- selected()
    n <- paste(nrow(ev), if (nrow(ev) == 1) "event" else "events")
    if (identical(input$event_match, "exact")) {
      return(n)
    }
    labels <- short_labels(ev[[input$event_field]])
    counts <- sort(table(labels), decreasing = TRUE)
    shown <- utils::head(counts, 4)
    paste0(
      n, ": ", paste0(names(shown), " (", shown, ")", collapse = ", "),
      if (length(counts) > length(shown)) ", ..."
    )
  })

  ## a new set of events starts from the first one
  n <- shiny::reactive(nrow(selected()))
  i <- shiny::reactiveVal(1)
  shiny::observeEvent(selected(), {
    i(1)
    shiny::updateSliderInput(session, "event_slider", min = 1, max = max(n(), 2), value = 1)
    shiny::updateNumericInput(session, "event_i", max = n(), value = 1)
  })
  set_event <- function(value) {
    if (!is.null(value) && !is.na(value)) i(min(max(1, round(value)), n()))
  }
  shiny::observeEvent(input$event_i, set_event(input$event_i))
  shiny::observeEvent(input$event_slider, set_event(input$event_slider))
  shiny::observe({
    shown <- i()
    if (!identical(as.numeric(shiny::isolate(input$event_i)), shown)) {
      shiny::updateNumericInput(session, "event_i", value = shown)
    }
    if (!identical(as.numeric(shiny::isolate(input$event_slider)), shown)) {
      shiny::updateSliderInput(session, "event_slider", value = shown)
    }
  })
  list(selected = selected, i = i, n = n)
}

#' A field changed by the app comes back from the browser as a change of that
#' field, sometimes after newer changes; taken as the user's, it would move
#' the window back, and the fields would chase each other. The values sent are
#' kept until they come back, and then ignored.
#' @noRd
sync_fields <- function(input) {
  sent <- new.env(parent = emptyenv())
  send <- function(id, value, update) {
    sent[[id]] <- c(sent[[id]], list(value))
    update(value)
  }
  came_back <- function(id, value) {
    same <- vapply(sent[[id]], function(v) {
      if (is.numeric(v)) {
        isTRUE(abs(as.numeric(value) - v) <= 1e-8 * max(1, abs(v)))
      } else {
        identical(as.character(v), as.character(value))
      }
    }, logical(1))
    if (!any(same)) {
      return(FALSE)
    }
    ## what was sent before it came back too, or never will
    sent[[id]] <- sent[[id]][-seq_len(max(which(same)))]
    TRUE
  }
  user_input <- function(id) {
    value <- input[[id]]
    !is.null(value) && !came_back(id, value)
  }
  list(sent = sent, send = send, user_input = user_input)
}

#' The window: around an event, or through the recording, kept in samples,
#' with the fields that show it in the chosen unit
#' @noRd
serve_window <- function(input, session, cfg, prep, events, fields) {
  srate <- cfg$srate
  send <- fields$send
  user_input <- fields$user_input
  unit <- shiny::reactiveVal("s")
  from <- shiny::reactiveVal(cfg$default_from)
  to <- shiny::reactiveVal(cfg$default_to)
  continuous <- shiny::reactiveVal(NULL)

  ## The order matters when several fields change at once: the unit is set
  ## first, so that the others are read in it; then a new recording is set
  ## up; then the length, so that the start is kept inside the recording for
  ## the length of the window.
  set_unit <- function(new) {
    if (!is.null(new) && !identical(new, unit())) {
      unit(new)
      shiny::updateSelectInput(session, "unit", selected = new)
      shiny::updateSelectInput(session, "unit_continuous", selected = new)
    }
  }
  shiny::observeEvent(input$unit, priority = 3, set_unit(input$unit))
  shiny::observeEvent(input$unit_continuous, priority = 3, set_unit(input$unit_continuous))
  shiny::observeEvent(prep(), priority = 2, {
    p <- prep()
    shiny::updateSelectInput(session, "segment", choices = p$bounds$.id)
    ## an ICA is browsed around its events when it has any; the signal keeps
    ## the mode it has
    if (cfg$is_ica) {
      shiny::updateRadioButtons(session, "mode",
        selected = if (nrow(p$events) > 0) "events" else "continuous"
      )
    }
    continuous(clamp_span(p$bounds, 0, cfg$default_length))
  })

  ## around events
  shiny::observeEvent(input$from, {
    shiny::req(user_input("from"), !is.na(input$from))
    from(duration_to_samples(input$from, unit(), srate))
  })
  shiny::observeEvent(input$to, {
    shiny::req(user_input("to"), !is.na(input$to))
    to(duration_to_samples(input$to, unit(), srate))
  })

  ## Through the recording, the window is kept as the position of its first
  ## sample, counting the samples of all the segments of the recording one
  ## after the other, and its length, so it goes on into the next segments.
  ## The segment and start in the fields are those of its first sample.
  set_continuous <- function(start = NULL, length = NULL) {
    cur <- continuous()
    shiny::req(cur)
    continuous(clamp_span(prep()$bounds, start %||% cur$start, length %||% cur$length))
  }
  start_of <- function() {
    w <- continuous()
    shiny::req(w)
    from_position(prep()$bounds, w$start)
  }
  shiny::observeEvent(input$segment, {
    shiny::req(user_input("segment"), nzchar(input$segment))
    b <- prep()$bounds
    id <- as.integer(input$segment)
    shiny::req(id %in% b$.id)
    if (!identical(id, start_of()$id)) set_continuous(start = to_position(b, id, b$first[b$.id == id]))
  })
  ## Start and Length are read on Enter or when the field is left. A value
  ## beyond what the recording allows is replaced by the one used, also when
  ## the window was already there and does not move, and an empty field shows
  ## the current value again: `rewrite` makes the fields be shown again, after
  ## all the changes of the moment.
  rewrite <- shiny::reactiveVal(0)
  shiny::observeEvent(input$start, {
    shiny::req(user_input("start"))
    if (!is.na(input$start)) {
      set_continuous(start = to_position(prep()$bounds, start_of()$id, position_to_sample(input$start, unit(), srate)))
    }
    rewrite(rewrite() + 1)
  })
  ## the slider places the start anywhere in the recording
  shiny::observeEvent(input$position_slider, {
    shiny::req(user_input("position_slider"))
    set_continuous(start = round(input$position_slider * scaling(srate, unit())))
  })
  shiny::observeEvent(input$length, priority = 1, {
    shiny::req(user_input("length"))
    if (!is.na(input$length)) {
      set_continuous(length = max(1, duration_to_samples(input$length, unit(), srate)))
    }
    rewrite(rewrite() + 1)
  })

  ## the fields follow the window and the unit
  show <- function(id, value, samples, position = FALSE) {
    shown <- shiny::isolate(input[[id]])
    read <- if (position) position_to_sample else duration_to_samples
    if (is.null(shown) || is.na(shown) || read(shown, unit(), srate) != samples) {
      send(id, value, function(v) shiny::updateNumericInput(session, id, value = v))
    }
  }
  shiny::observe({
    u <- unit()
    show("from", signif(from() / scaling(srate, u), 6), from())
    show("to", signif(to() / scaling(srate, u), 6), to())
  })
  shiny::observe({
    rewrite()
    w <- continuous()
    shiny::req(w)
    u <- unit()
    st <- start_of()
    if (!identical(shiny::isolate(input$segment), as.character(st$id))) {
      send("segment", as.character(st$id), function(v) shiny::updateSelectInput(session, "segment", selected = v))
    }
    show("start", signif(sample_to_position(st$sample, u, srate), 6), st$sample, position = TRUE)
    show("length", signif(w$length / scaling(srate, u), 6), w$length)
  })
  ## The slider spans the whole recording, from its first sample to its last.
  ## It moves in milliseconds or samples, so that its labels are short, and it
  ## shows the start of the window rounded to them. Its range is sent only when
  ## it changes, and its value only when it is not the one shown: the browser
  ## does not send back a value that did not change, and it would be taken for
  ## an echo later.
  slider_range <- NULL
  shiny::observe({
    w <- continuous()
    shiny::req(w)
    k <- scaling(srate, unit())
    digits <- if (unit() == "s") 3 else 0
    value <- round(w$start / k, digits)
    last_start <- recording_length(prep()$bounds) - 1
    range <- c(last_start, k)
    shown <- shiny::isolate(input$position_slider)
    moved <- is.null(shown) || abs(shown - value) > 10^-digits / 2
    if (!identical(range, slider_range)) {
      slider_range <<- range
      shiny::updateSliderInput(session, "position_slider",
        min = 0, max = round(max(1, last_start) / k, digits), step = 10^-digits
      )
    }
    if (moved) {
      send("position_slider", value, function(v) {
        shiny::updateSliderInput(session, "position_slider", value = v)
      })
    }
  })

  ## the window: the part of each segment it covers, the event it is around,
  ## and the segment that S and the button select (the one of the event, or
  ## the first one shown)
  window <- shiny::reactive({
    p <- prep()
    shiny::req(input$mode)
    if (input$mode == "events") {
      event_window(p$bounds, events$selected(), events$i(), from(), to(), unit(), srate)
    } else {
      span <- continuous()
      shiny::req(span)
      continuous_window(p$bounds, span, unit(), srate)
    }
  })
  ## the buttons are grayed out at the first and last windows
  shiny::observe({
    w <- window()
    shiny::updateActionButton(session, "prev", disabled = w$at_start)
    shiny::updateActionButton(session, "next", disabled = w$at_end)
  })
  move <- function(step) {
    shiny::req(input$mode)
    if (input$mode == "events") {
      events$i(min(max(1, events$i() + step), events$n()))
    } else {
      w <- continuous()
      shiny::req(w)
      set_continuous(start = w$start + step * w$length)
    }
  }
  shiny::observeEvent(input$prev, move(-1))
  shiny::observeEvent(input$`next`, move(1))
  list(unit = unit, continuous = continuous, window = window, move = move)
}

#' The window around event `i` of `ev`, from `from` to `to` samples around it
#' @noRd
event_window <- function(bounds, ev, i, from, to, unit, srate) {
  i <- min(i, nrow(ev))
  span <- event_span(bounds, ev[i], from = from, to = to)
  list(
    span = span, pieces = window_pieces(bounds, span),
    anchor = list(id = ev$.id[i], sample = ev$.initial[i]), focus = ev$.id[i],
    at_start = i == 1, at_end = i == nrow(ev),
    label = sprintf(
      "Event %d of %d: %s \u00b7 %s at %s",
      i, nrow(ev), ev$.type[i], ev$.description[i], format_position(ev$.initial[i], unit, srate)
    )
  )
}

#' The window through the recording that `span` covers
#' @noRd
continuous_window <- function(bounds, span, unit, srate) {
  pieces <- window_pieces(bounds, span)
  n <- nrow(pieces)
  list(
    span = span, pieces = pieces, anchor = NULL, focus = pieces$.id[1],
    at_start = span$start <= 0,
    at_end = span$start + span$length >= recording_length(bounds),
    label = if (n == 1) {
      sprintf(
        "Segment %d, %s to %s", pieces$.id, format_position(pieces$first, unit, srate),
        format_position(pieces$last, unit, srate)
      )
    } else {
      sprintf(
        "Segments %d to %d, %s to %s", pieces$.id[1], pieces$.id[n],
        format_position(pieces$first[1], unit, srate), format_position(pieces$last[n], unit, srate)
      )
    }
  )
}

#' The zoom of the amplitudes: the buttons and keys multiply it by the square
#' root of 2, and the field sets it by hand, between 1/64 and 64
#' @noRd
serve_zoom <- function(input, session) {
  zoom <- shiny::reactiveVal(1)
  set_zoom <- function(value) {
    if (!is.null(value) && !is.na(value) && value > 0) zoom(min(64, max(1 / 64, value)))
  }
  step <- function(step) set_zoom(zoom() * sqrt(2)^step)
  shiny::observeEvent(input$zoom_in, step(1))
  shiny::observeEvent(input$zoom_out, step(-1))
  shiny::observeEvent(input$zoom, {
    set_zoom(input$zoom)
    ## a value out of range shows the multiplier used instead; an empty
    ## field is left alone, it is empty while a new number is typed
    z <- zoom()
    if (!is.na(input$zoom) && abs(input$zoom - z) > 1e-3 * z) {
      shiny::updateNumericInput(session, "zoom", value = signif(z, 3))
    }
  })
  shiny::observe({
    z <- zoom()
    shown <- shiny::isolate(input$zoom)
    if (is.null(shown) || is.na(shown) || abs(shown - z) > 1e-3 * z) {
      shiny::updateNumericInput(session, "zoom", value = signif(z, 3))
    }
  })
  list(zoom = zoom, step = step)
}

#' The components shown, and their labels and orders, which depend on the
#' filter of the EOG channels; for an eeg_lst there are none
#' @noRd
serve_components <- function(input, session, cfg, prep) {
  if (!cfg$is_ica) {
    return(list(components = shiny::reactive(character(0)), summaries = NULL))
  }
  eog_freq <- shiny::debounce(shiny::reactive({
    if (!isTRUE(input$eog_filter %||% !is.null(cfg$eog_freq))) {
      return(NULL)
    }
    freq <- as.numeric(c(input$eog_low %||% cfg$eog_freq[1], input$eog_high %||% cfg$eog_freq[2]))
    if (all(is.na(freq))) NULL else freq
  }), 800)
  ## computed once for each recording and filter
  cache <- new.env(parent = emptyenv())
  summaries <- shiny::reactive({
    p <- prep()
    freq <- eog_freq()
    key <- paste(p$recording, toString(freq))
    if (is.null(cache[[key]])) {
      shiny::withProgress(
        message = "Correlating the components with the EOG channels...",
        cache[[key]] <- browse_ica_summaries(p, cfg$eog, freq)
      )
    }
    cache[[key]]
  })
  ## the first components in the chosen order; they can then be edited
  shiny::observeEvent(
    list(prep(), input$order, input$n_components, if (identical(input$order, "cor")) summaries()),
    {
      shiny::req(input$order)
      ord <- summaries()$order[[input$order]]
      n <- if (is.na(input$n_components)) cfg$n_components else input$n_components
      shiny::updateSelectizeInput(session, "components", choices = ord, selected = utils::head(ord, n))
    }
  )
  ## redrawing waits until the components stop changing
  components <- shiny::debounce(shiny::reactive(input$components), 1000)
  list(components = components, summaries = summaries)
}

#' What is selected, and returned when the app closes: the components of each
#' recording, or the .id of the segments
#' @noRd
serve_selection <- function(input, session, cfg, prep, window) {
  marks <- shiny::reactiveVal(stats::setNames(rep(list(character(0)), length(cfg$recs)), cfg$recs))
  segments <- shiny::reactiveVal(integer(0))

  if (cfg$is_ica) {
    ## a click on a topography selects its component, or deselects it; the
    ## selection of each recording is kept while another one is shown
    shiny::observeEvent(prep(), priority = 2, {
      p <- prep()
      shiny::updateSelectizeInput(session, "selected", choices = p$order_var, selected = marks()[[p$recording]])
    })
    shiny::observeEvent(input$selected, ignoreNULL = FALSE, ignoreInit = TRUE, {
      m <- marks()
      m[[prep()$recording]] <- as.character(input$selected)
      marks(m)
    })
    shiny::observeEvent(input$topo_click, {
      comp <- input$topo_click$panelvar1
      shiny::req(comp)
      m <- marks()
      rec <- prep()$recording
      m[[rec]] <- if (comp %in% m[[rec]]) setdiff(m[[rec]], comp) else c(m[[rec]], comp)
      marks(m)
      shiny::updateSelectizeInput(session, "selected", selected = m[[rec]])
    })
  }

  ## a click on a segment selects it, or deselects it; the S key and the
  ## button do it for the segment of the event, or the first one shown; the
  ## field lists the selected segments and can edit them
  toggle_segment <- function(id = window()$focus) {
    m <- segments()
    segments(if (id %in% m) setdiff(m, id) else sort(c(m, id)))
  }
  if (cfg$can_select_segments) {
    shiny::observeEvent(prep(), priority = 2, {
      shiny::updateSelectizeInput(session, "selected_segments",
        choices = cfg$segment_ids, selected = shiny::isolate(segments())
      )
    })
    shiny::observeEvent(input$select_segment, toggle_segment())
    shiny::observeEvent(input$trace_click, toggle_segment(clicked_segment(input$trace_click, window())))
    shiny::observeEvent(input$selected_segments, ignoreNULL = FALSE, ignoreInit = TRUE, {
      segments(sort(as.integer(input$selected_segments)))
    })
    shiny::observe({
      m <- segments()
      if (!setequal(as.integer(shiny::isolate(input$selected_segments)), m)) {
        shiny::updateSelectizeInput(session, "selected_segments", selected = m)
      }
    })
    shiny::observe({
      id <- window()$focus
      shiny::updateActionButton(session, "select_segment",
        label = paste(if (id %in% segments()) "Deselect segment" else "Select segment", id)
      )
    })
  }

  ## NULL when there is nothing to select from
  result <- function() {
    if (cfg$is_ica) marks() else if (cfg$can_select_segments) segments()
  }
  list(marks = marks, segments = segments, toggle_segment = toggle_segment, result = result)
}

#' What is drawn: the header, the traces, and the topographies
#' @noRd
serve_plots <- function(input, output, session, cfg, prep, win, comps, zoom, selection) {
  components <- comps$components
  ## redrawing waits until the channels stop changing
  channels <- shiny::debounce(shiny::reactive(input$channels), 1000)

  output$where <- shiny::renderText({
    w <- win$window()
    paste0(
      w$label,
      if (cfg$can_select_segments && w$focus %in% selection$segments()) {
        paste(" \u00b7 segment", w$focus, "selected")
      }
    )
  })

  negative_up <- shiny::reactive(if (is.null(input$polarity)) cfg$negative_up else input$polarity == "down")
  scale <- shiny::reactive({
    amplitude_scale(prep(), components(), channels(), input$scale %||% "shared", zoom(),
      amp_unit = cfg$amp_unit, negative_up = negative_up()
    )
  })
  output$scale_text <- shiny::renderText(scale()$text)

  n_traces <- shiny::reactive(length(components()) + length(channels()))
  output$activations <- shiny::renderPlot(
    {
      p <- prep()
      w <- win$window()
      shiny::validate(shiny::need(
        n_traces() > 0,
        if (cfg$is_ica) "Choose components or channels to show." else "Choose channels to show."
      ))
      activations_plot(p, w,
        components = components(), channels = channels(),
        marked = selection$marks()[[p$recording]], unit = win$unit(), srate = cfg$srate,
        scale = scale(), selected_segments = selection$segments(), cut = isTRUE(input$cut),
        negative_up = negative_up()
      )
    },
    ## the traces fill the card, and it scrolls when there are too many
    height = function() {
      max(session$clientData$output_activations_height %||% 400, 60 + 28 * n_traces())
    }
  )

  ## the heads keep their size, and the card scrolls when there are many
  n_heads <- shiny::reactive({
    if (cfg$is_ica) {
      length(components())
    } else if (isTRUE(input$topo_average)) {
      1
    } else {
      nrow(win$window()$pieces)
    }
  })
  topo_size <- shiny::reactive({
    n <- max(1, n_heads())
    ncol <- min(if (cfg$is_ica) 4 else 2, n)
    width <- session$clientData$output_topographies_width %||% 500
    panel <- min(floor(width / ncol), 300)
    list(ncol = ncol, width = ncol * panel, height = ceiling(n / ncol) * (panel + 40) + if (cfg$is_ica) 0 else 60)
  })
  output$topographies <- shiny::renderPlot(
    {
      p <- prep()
      if (cfg$is_ica) {
        shiny::validate(shiny::need(length(components()) > 0, "Choose components to show."))
        topographies_plot(p, comps$summaries()$labels, components(),
          marked = selection$marks()[[p$recording]], electrodes = isTRUE(input$electrodes),
          ncol = topo_size()$ncol
        )
      } else {
        shiny::validate(shiny::need(
          nrow(electrode_positions(p$data)) > 0,
          "The channels have no positions: add a layout to see the topography."
        ))
        window_topo_plot(p, win$window(),
          average = isTRUE(input$topo_average), selected = selection$segments(),
          electrodes = isTRUE(input$electrodes), ncol = topo_size()$ncol
        )
      }
    },
    width = function() topo_size()$width,
    height = function() topo_size()$height
  )
  list(n_heads = n_heads)
}

#' The arrow keys move the window and zoom the amplitudes, and S selects the
#' segment shown
#' @noRd
serve_keys <- function(input, cfg, move, step_zoom, toggle_segment) {
  shiny::observeEvent(input$arrow_key, {
    switch(input$arrow_key$key,
      ArrowLeft = move(-1),
      ArrowRight = move(1),
      ArrowUp = step_zoom(1),
      ArrowDown = step_zoom(-1),
      s = if (cfg$can_select_segments) toggle_segment()
    )
  })
}

## Sends the arrow keys and S to the server, unless the focus is in a field,
## where they move the cursor, change the number, or are typed
browse_keys_js <- "
document.addEventListener('keydown', function(e) {
  var key = e.key === 'S' ? 's' : e.key;
  if (['ArrowLeft', 'ArrowRight', 'ArrowUp', 'ArrowDown', 's'].indexOf(key) < 0) return;
  if (e.ctrlKey || e.metaKey || e.altKey) return;
  if (e.target.closest('input, textarea, select, [contenteditable], .irs')) return;
  e.preventDefault();
  Shiny.setInputValue('arrow_key', {key: key}, {priority: 'event'});
});
"

#' A label with an information sign that shows `tip` when the pointer is on it
#' @noRd
tip_label <- function(label, tip) {
  shiny::span(label, bslib::tooltip(shiny::span(class = "browse-tip", "\u24d8"), tip))
}

browse_css <- "
.browse-row { align-items: flex-end; }
.browse-row > * { flex: 1 1 0; min-width: 0; }
.browse-scroll { overflow-y: auto; }
.browse-wrap { overflow-wrap: anywhere; }
.browse-zoom .form-group { margin-bottom: 0; }
.browse-tip { color: var(--bs-secondary-color); cursor: help; margin-left: .25em; }
"

#' Everything eeg_browse() needs from one recording that does not depend on the
#' window: its data, where its segments start and end, its events, and the
#' typical standard deviation of each trace
#' @noRd
browse_eeg_prep <- function(data, rec) {
  one <- filter_recording(data, rec)
  list(
    recording = rec,
    data = one,
    bounds = segment_bounds(one$.signal),
    events = events_tbl(one) %>%
      tidytable::mutate(.initial = as.integer(.initial), .final = as.integer(.final)) %>%
      tidytable::arrange(.id, .initial),
    sd = typical_sd(one$.signal, channel_names(one), chunk = round(sampling_rate(one)))
  )
}

#' The same for one recording of an ICA, with the typical standard deviations
#' of the activations of the components too (as eeg_ica_show() draws them), the
#' variance each component explains, and their topographies
#' @noRd
browse_ica_prep <- function(data, rec) {
  p <- browse_eeg_prep(data, rec)
  components <- component_names(p$data)
  chunk <- round(sampling_rate(p$data))
  ## only the stretches that typical_sd() uses are unmixed; chunked again,
  ## they are the same stretches
  some <- p$data
  some$.signal <- some$.signal[unlist(chunk_rows(some$.signal, chunk))]
  activations <- eeg_ica_show(some, tidyselect::everything())$.signal
  p$sd <- c(typical_sd(activations, components, chunk), p$sd)
  var_tbl <- eeg_ica_var_tbl(p$data)
  c(p, list(
    var = var_tbl,
    order_var = as.character(var_tbl$.ICA),
    topo = components_topo_tbl(p$data)
  ))
}

#' The labels of the topographies (the variance each component explains, and
#' its correlations with the EOG channels, filtered with the cutoffs `freq`),
#' and the orders of the components by variance and by correlation
#' @noRd
browse_ica_summaries <- function(p, eog, freq) {
  .ICA <- EOG <- cor <- cors <- max_cor <- NULL
  cor_tbl <- if (length(eog) > 0) {
    p$data %>%
      filter_eog(eog, freq) %>%
      eeg_ica_cor_tbl(tidyselect::all_of(eog))
  } else {
    tidytable::tidytable(EOG = character(0), .ICA = character(0), cor = numeric(0))
  }
  by_component <- cor_tbl %>%
    tidytable::mutate(.ICA = as.character(.ICA)) %>%
    tidytable::arrange(EOG) %>%
    tidytable::summarize(
      cors = paste0(eog_abbreviation(EOG), " ", sprintf("%.2f", cor), collapse = " \u00b7 "),
      ## -Inf avoids the warning of max() when there are no EOG channels
      max_cor = max(abs(cor), -Inf),
      .by = .ICA
    )
  components <- p$var %>%
    tidytable::mutate(.ICA = as.character(.ICA)) %>%
    tidytable::left_join(by_component, by = ".ICA") %>%
    tidytable::mutate(label = paste0(
      .ICA, " \u00b7 ", sprintf("%.1f%%", 100 * var),
      tidytable::if_else(is.na(cors), "", paste0("\n", cors))
    ))
  list(
    cor = cor_tbl,
    labels = stats::setNames(components$label, components$.ICA),
    order = list(
      var = p$order_var,
      cor = if (all(is.na(components$max_cor))) p$order_var else components$.ICA[order(-components$max_cor)]
    )
  )
}

#' Filters the EOG channels: a band-pass filter with two cutoffs, a high-pass
#' filter when the second is NA, a low-pass filter when the first is NA, and
#' no filter when `freq` is NULL
#' @noRd
filter_eog <- function(data, eog, freq) {
  if (is.null(freq) || all(is.na(freq))) {
    return(data)
  }
  if (!anyNA(freq)) {
    eeg_filt_band_pass(data, tidyselect::all_of(!!eog), .freq = freq)
  } else if (is.na(freq[2])) {
    eeg_filt_high_pass(data, tidyselect::all_of(!!eog), .freq = freq[1])
  } else {
    eeg_filt_low_pass(data, tidyselect::all_of(!!eog), .freq = freq[2])
  }
}

#' The events whose `field` (".description" or ".type") is one of `values`,
#' or starts with, ends with, contains, or matches the regular expression
#' `pattern`
#' @noRd
match_events <- function(events, field, how, values = NULL, pattern = "") {
  x <- events[[field]]
  keep <- switch(how,
    exact = x %in% values,
    starts = startsWith(x, pattern),
    ends = endsWith(x, pattern),
    contains = grepl(pattern, x, fixed = TRUE),
    regex = grepl(pattern, x),
    stop("Unknown way of matching events: ", how, call. = FALSE)
  )
  events[keep %in% TRUE]
}

## Units: as in as_time() and as_sample_int(), time 0 is sample 1, and samples
## are not shifted
duration_to_samples <- function(x, unit, srate) round(x * scaling(srate, unit))
position_to_sample <- function(x, unit, srate) {
  round(x * scaling(srate, unit) + if (unit == "samples") 0 else 1)
}
sample_to_position <- function(s, unit, srate) {
  (as.numeric(s) - if (unit == "samples") 0 else 1) / scaling(srate, unit)
}
format_position <- function(s, unit, srate) {
  paste(signif(sample_to_position(s, unit, srate), 6), unit)
}

## Windows can go on from one segment into the next: the segments of a
## recording are laid one after the other, and a window is a range of
## positions in that sequence, counted from 0

#' The first and last sample of each segment, how many samples it has, and the
#' position where it starts in the sequence of segments
#' @noRd
segment_bounds <- function(signal) {
  .sample <- first <- last <- n <- NULL
  signal %>%
    tidytable::summarize(first = as.integer(min(.sample)), last = as.integer(max(.sample)), .by = .id) %>%
    tidytable::mutate(n = last - first + 1L, offset = cumsum(n) - n)
}
recording_length <- function(bounds) sum(bounds$n)

#' The position of a sample of a segment, and the segment and sample of a
#' position
#' @noRd
to_position <- function(bounds, id, sample) {
  i <- match(id, bounds$.id)
  as.integer(bounds$offset[i] + sample - bounds$first[i])
}
from_position <- function(bounds, pos) {
  i <- findInterval(pos, bounds$offset)
  list(id = bounds$.id[i], sample = as.integer(bounds$first[i] + pos - bounds$offset[i]))
}

#' A window through the recording: it starts at position `start`, anywhere in
#' the recording, and lasts `length` samples, at most the recording; near the
#' end, it stops with the recording (see window_pieces())
#' @noRd
clamp_span <- function(bounds, start, length) {
  total <- recording_length(bounds)
  length <- min(max(1, round(length)), total)
  list(start = as.integer(min(max(round(start), 0), total - 1)), length = as.integer(length))
}

#' A window of `length` samples from position `start`, moved back inside the
#' recording when it goes past an edge, and shortened only when the recording
#' is shorter; for the windows around events, which keep their length
#' @noRd
fit_span <- function(bounds, start, length) {
  total <- recording_length(bounds)
  length <- min(max(1, round(length)), total)
  list(start = as.integer(min(max(round(start), 0), total - length)), length = as.integer(length))
}

#' The window around one event: `from` and `to` are in samples relative to its
#' onset, in either order
#' @noRd
event_span <- function(bounds, event, from, to) {
  anchor <- to_position(bounds, event$.id, event$.initial)
  fit_span(bounds, anchor + min(from, to), abs(to - from) + 1)
}

#' The part of each segment that a window covers
#' @noRd
window_pieces <- function(bounds, span) {
  first <- n <- offset <- from <- to <- NULL
  end <- span$start + span$length - 1L
  bounds %>%
    tidytable::filter(offset + n > span$start, offset <= end) %>%
    tidytable::transmute(
      .id,
      from = first + pmax(span$start, offset) - offset,
      to = first + pmin(end, offset + n - 1L) - offset
    ) %>%
    tidytable::rename(first = from, last = to)
}

#' Whether each sample is in the window, for eeg_filter()
#' @noRd
in_window <- function(.id, .sample, pieces) {
  i <- match(.id, pieces$.id)
  !is.na(i) & .sample >= pieces$first[i] & .sample <= pieces$last[i]
}

#' The segment of a click on the signal, from the column it fell in, or else
#' the segment of the event, or the first one shown
#' @noRd
clicked_segment <- function(click, w) {
  m <- click$mapping
  for (nm in names(m)) {
    if (identical(m[[nm]], ".id") && !is.null(click[[nm]])) {
      return(as.integer(click[[nm]]))
    }
  }
  w$focus
}

#' The traces in the window, in long format: the channels, and the activations
#' of the components as eeg_ica_show() gives them, each one centered in each
#' segment, as their offsets can differ
#' @noRd
window_tbl <- function(p, w, components, channels) {
  .id <- .sample <- .key <- .value <- NULL
  shown <- eeg_filter(p$data, in_window(.id, .sample, !!w$pieces))
  if (length(components) > 0) shown <- eeg_ica_show(shown, tidyselect::all_of(components))
  shown$.signal %>%
    tidytable::select(.id, .sample, tidyselect::all_of(c(components, channels))) %>%
    tidytable::pivot_longer(-c(.id, .sample), names_to = ".key", values_to = ".value") %>%
    tidytable::mutate(.value = as.vector(.value)) %>%
    tidytable::mutate(.value = .value - mean(.value, na.rm = TRUE), .by = c(.id, .key)) %>%
    tidytable::mutate(
      .sample = as.integer(.sample),
      .kind = tidytable::if_else(.key %in% components, "component", "channel"),
      .key = factor(.key, levels = c(components, channels))
    )
}

#' The typical standard deviation of each of the `columns` of `signal`: the
#' median of their standard deviations in stretches of `chunk` samples of each
#' segment, each one estimated with the MAD (scaled to match the SD of normal
#' data). Unlike the standard deviation of the whole recording, it ignores slow
#' drifts, which would flatten unfiltered channels, and large events such as
#' blinks, both across the stretches and inside them. At most `max_chunks`
#' stretches, spread over the recording, are used: more barely change a median
#' and a long recording has thousands
#' @noRd
typical_sd <- function(signal, columns, chunk, max_chunks = 300) {
  rows <- chunk_rows(signal, chunk, max_chunks)
  vapply(columns, function(col) {
    x <- as.numeric(signal[[col]])
    stats::median(vapply(rows, function(r) stats::mad(x[r], na.rm = TRUE), numeric(1)), na.rm = TRUE)
  }, numeric(1))
}

#' The rows of the stretches that typical_sd() uses, one integer vector per
#' stretch; the signal is sorted by segment and sample
#' @noRd
chunk_rows <- function(signal, chunk, max_chunks = 300) {
  starts <- which((data.table::rowid(signal$.id) - 1L) %% chunk == 0L)
  ends <- c(starts[-1] - 1L, nrow(signal))
  if (length(starts) > max_chunks) {
    keep <- unique(round(seq(1, length(starts), length.out = max_chunks)))
    starts <- starts[keep]
    ends <- ends[keep]
  }
  Map(seq.int, starts, ends)
}

#' How the amplitudes are scaled: each trace is divided by `half` times its
#' reference, so that the panel of each trace spans -1 to 1. The reference is
#' the typical standard deviation over the recording, of each trace or pooled
#' over the components and over the channels
#' @noRd
amplitude_scale <- function(p, components, channels, scale, zoom, amp_unit = NULL,
                            negative_up = FALSE) {
  sd <- p$sd[c(components, channels)]
  sd[!is.finite(sd) | sd == 0] <- 1
  ## a shared scale is one for the components and one for the channels
  pooled <- function(keys) sqrt(mean(sd[keys]^2))
  ref <- if (scale == "shared") {
    c(rep(pooled(components), length(components)), rep(pooled(channels), length(channels)))
  } else {
    unname(sd)
  }
  names(ref) <- names(sd)
  half <- 4 / zoom
  fmt <- function(x) format(signif(x, 2), big.mark = ",", scientific = FALSE, drop0trailing = TRUE)
  ## in the unit of the channels, how far the edge of a row is from its baseline
  channel_half <- if (scale == "shared" && length(channels) > 0) half * pooled(channels)
  height <- if (scale == "shared") {
    paste(c(
      if (length(channels) > 0) paste0(fmt(2 * channel_half), if (!is.null(amp_unit)) paste0(" ", amp_unit), " for the channels"),
      if (length(components) > 0) paste0(fmt(2 * half), " typical SDs for the components")
    ), collapse = " and ")
  } else {
    paste0(fmt(2 * half), " times the typical SD of its trace")
  }
  text <- paste0("Height of a row: ", height, "; ", if (negative_up) "negative" else "positive", " up")
  list(ref = ref, half = half, text = text, channel_half = channel_half, amp_unit = amp_unit)
}

#' The largest round number, 1, 2, or 5 times a power of 10, that is not larger
#' than `x`
#' @noRd
round_below <- function(x) {
  power <- 10^floor(log10(x))
  steps <- c(1, 2, 5)
  power * max(steps[steps <= x / power + 1e-9])
}

#' The events in the window, cut at its edges, in the unit shown; an event on
#' one channel only when that channel is shown
#' @noRd
window_events <- function(events, pieces, keys, unit, srate) {
  .final <- .initial <- .channel <- .description <- first <- last <- NULL
  events %>%
    tidytable::inner_join(pieces, by = ".id") %>%
    tidytable::filter(.final >= first, .initial <= last, is.na(.channel) | .channel %in% keys) %>%
    tidytable::mutate(
      xmin = sample_to_position(pmax(.initial, first), unit, srate),
      xmax = sample_to_position(pmin(.final, last), unit, srate),
      label = short_description(.description)
    )
}

activations_plot <- function(p, w, components, channels, marked, unit, srate, scale,
                             selected_segments = integer(0), cut = FALSE, negative_up = FALSE) {
  .x <- .y <- .value <- .key <- .kind <- .marked <- .center <- .sample <- NULL
  .channel <- .final <- .initial <- .type <- xmin <- xmax <- ymin <- ymax <- label <- x <- NULL
  ## All the traces are drawn in one panel, each around its own baseline, the
  ## first on top, which is much faster than one panel per trace. Each trace
  ## has a row from -1 to 1 around its baseline, and larger amplitudes go on
  ## into the rows around it, as in any plot; with `cut`, what goes beyond the
  ## row is not drawn (it is never flattened at the edge).
  keys <- c(components, channels)
  centers <- stats::setNames(2 * (rev(seq_along(keys)) - 1), keys)
  up <- if (negative_up) -1 else 1
  tbl <- window_tbl(p, w, components, channels) %>%
    tidytable::mutate(
      .x = sample_to_position(.sample, unit, srate),
      .center = centers[as.character(.key)],
      .y = up * .value / (scale$ref[as.character(.key)] * scale$half) + .center,
      .marked = .key %in% marked
    )
  pieces <- w$pieces
  ## a window over several segments shows each one in its own column
  several <- nrow(pieces) > 1

  plot <- ggplot2::ggplot(tbl, ggplot2::aes(x = .x, y = .y, group = .key))
  ## the selected segments are tinted red
  selected <- intersect(pieces$.id, selected_segments)
  if (length(selected) > 0) {
    plot <- plot + ggplot2::geom_rect(
      data = data.frame(.id = selected), xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
      fill = "#c0392b", alpha = .08, inherit.aes = FALSE
    )
  }
  plot <- plot + ggplot2::geom_hline(yintercept = centers, color = "gray88")
  ## events on one channel are drawn on the row of that channel only
  ev <- window_events(p$events, pieces, keys, unit, srate) %>%
    tidytable::mutate(
      ymin = tidytable::if_else(is.na(.channel), -Inf, centers[.channel] - 1),
      ymax = tidytable::if_else(is.na(.channel), Inf, centers[.channel] + 1)
    )
  types <- sort(unique(ev$.type))
  type_colors <- stats::setNames(rep_len(event_palette, length(types)), types)
  if (nrow(ev) > 0) {
    long <- tidytable::filter(ev, .final > .initial)
    if (nrow(long) > 0) {
      plot <- plot + ggplot2::geom_rect(
        data = long, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = .type),
        alpha = .3, inherit.aes = FALSE
      ) +
        ggplot2::scale_fill_manual(values = type_colors, breaks = types, name = NULL)
    }
    point <- tidytable::filter(ev, .final == .initial)
    if (nrow(point) > 0) {
      plot <- plot + ggplot2::geom_segment(
        data = point, ggplot2::aes(x = xmin, xend = xmin, y = ymin, yend = ymax, color = .type),
        linewidth = .8, inherit.aes = FALSE
      )
    }
    ## one label per event, at the top, while they are few enough to read
    if (nrow(ev) <= 30) {
      labels <- tidytable::distinct(ev, .id, xmin, label)
      plot <- plot + ggplot2::geom_text(
        data = labels, ggplot2::aes(x = xmin, y = Inf, label = label),
        hjust = -.05, vjust = 1.2, size = 4, color = "gray20", inherit.aes = FALSE
      )
    }
  }
  if (!is.null(w$anchor)) {
    plot <- plot + ggplot2::geom_vline(
      data = data.frame(.id = w$anchor$id, x = sample_to_position(w$anchor$sample, unit, srate)),
      ggplot2::aes(xintercept = x), linetype = "dashed"
    )
  }
  ## in a recording with several segments, the .id is always on top
  if (nrow(p$bounds) > 1) {
    segment_label <- function(id) paste0(".id ", id, ifelse(as.integer(id) %in% selected_segments, " \u2713", ""))
    plot <- plot + ggplot2::facet_grid(. ~ .id,
      scales = "free_x", space = "free_x",
      labeller = ggplot2::labeller(.id = segment_label)
    )
  }
  ## a scale bar next to the lowest channel, at the right of the last segment:
  ## a round amplitude in the unit of the channels, with + at its positive end
  if (!is.null(scale$channel_half) && length(channels) > 0) {
    amplitude <- round_below(scale$channel_half)
    last <- pieces$.id[nrow(pieces)]
    xs <- range(tbl$.x[tbl$.id == last])
    bar <- data.frame(
      .id = last, x = xs[2] + .03 * diff(xs),
      y = centers[[channels[length(channels)]]],
      yend = centers[[channels[length(channels)]]] + up * amplitude / scale$channel_half
    )
    fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, drop0trailing = TRUE)
    plot <- plot +
      ggplot2::geom_segment(
        data = bar, ggplot2::aes(x = x, xend = x, y = y, yend = yend),
        linewidth = 1, inherit.aes = FALSE
      ) +
      ggplot2::geom_text(
        data = bar, ggplot2::aes(x = x, y = yend, label = "+"),
        vjust = if (negative_up) 1.2 else -.3, size = 4, inherit.aes = FALSE
      ) +
      ggplot2::geom_text(
        data = bar,
        ggplot2::aes(x = x, y = (y + yend) / 2, label = paste0(" ", fmt(amplitude), if (!is.null(scale$amp_unit)) paste0(" ", scale$amp_unit))),
        hjust = 0, size = 3.5, inherit.aes = FALSE
      )
  }
  ## the lines of the traces and the events share the color scale
  traces <- if (cut) {
    ggplot2::geom_segment(
      data = cut_at_rows(tbl),
      ggplot2::aes(x = .x, y = .y, xend = .xend, yend = .yend, color = ifelse(.marked, "marked", .kind)),
      linewidth = .45
    )
  } else {
    ggplot2::geom_line(ggplot2::aes(color = ifelse(.marked, "marked", .kind)), linewidth = .45)
  }
  plot +
    traces +
    ggplot2::scale_color_manual(
      values = c(component = "black", channel = "#1f5fa8", marked = "#c0392b", type_colors),
      breaks = types, name = NULL
    ) +
    ## large amplitudes of the top and bottom traces also go beyond the panel
    ggplot2::coord_cartesian(ylim = c(-1, max(centers) + 1), expand = FALSE, clip = "off") +
    ggplot2::scale_y_continuous(breaks = centers, labels = names(centers)) +
    ggplot2::scale_x_continuous(
      if (unit == "samples") "Sample" else paste0("Time (", unit, ")"),
      n.breaks = if (several) 3 else NULL
    ) +
    ggplot2::labs(y = NULL) +
    theme_eeguana() +
    ggplot2::theme(
      text = ggplot2::element_text(size = 14),
      axis.text.y = ggplot2::element_text(size = 13, color = "black"),
      axis.ticks.y = ggplot2::element_blank(),
      strip.text.x = ggplot2::element_text(size = 12),
      axis.text.x = ggplot2::element_text(size = 11),
      panel.spacing.x = ggplot2::unit(.4, "lines"),
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 13),
      ## room for large amplitudes of the top trace, and for the scale bar
      plot.margin = ggplot2::margin(t = 30, r = 60, b = 5, l = 5)
    )
}

#' The traces as the segments between consecutive samples, cut where they
#' leave the row of their trace, from -1 to 1 around its baseline, so that the
#' lines reach the edge of the row and stop there
#' @noRd
cut_at_rows <- function(tbl) {
  .x <- .y <- .xend <- .yend <- .key <- .id <- .sample <- .center <- .from <- .to <- NULL
  tbl %>%
    tidytable::arrange(.key, .id, .sample) %>%
    tidytable::mutate(.xend = tidytable::lead(.x), .yend = tidytable::lead(.y), .by = c(.key, .id)) %>%
    tidytable::filter(!is.na(.y), !is.na(.yend)) %>%
    ## the steps entirely above or below the row are not drawn
    tidytable::filter(pmin(.y, .yend) <= .center + 1, pmax(.y, .yend) >= .center - 1) %>%
    tidytable::mutate(
      .from = to_row_edge(.x, .y, .xend, .yend, .center),
      .to = to_row_edge(.xend, .yend, .x, .y, .center),
      .y = pmin(pmax(.y, .center - 1), .center + 1),
      .yend = pmin(pmax(.yend, .center - 1), .center + 1),
      .x = .from,
      .xend = .to
    ) %>%
    tidytable::select(-.from, -.to)
}

#' Where the step from (xa, ya) to (xb, yb) reaches the edge of the row around
#' `center` that ya is beyond, or xa when ya is inside the row
#' @noRd
to_row_edge <- function(xa, ya, xb, yb, center) {
  edge <- pmin(pmax(ya, center - 1), center + 1)
  tidytable::if_else(edge == ya, xa, xa + (edge - ya) / (yb - ya) * (xb - xa))

}

#' The topography of the mean of each channel over the part of the window in
#' each segment, or over all of the window with `average`, as long tables
#' interpolated for plot_topo(); only the channels with positions count
#' @noRd
window_topo_tbl <- function(p, w, average = FALSE) {
  .id <- .sample <- .key <- .value <- NULL
  channels <- electrode_positions(p$data)$.key
  by <- if (average) character(0) else ".id"
  means <- eeg_filter(p$data, in_window(.id, .sample, !!w$pieces))$.signal %>%
    tidytable::summarize(
      tidytable::across(tidyselect::all_of(channels), function(x) mean(x, na.rm = TRUE)),
      .by = tidyselect::all_of(by)
    )
  if (average) means <- tidytable::mutate(means, .id = "all")
  means %>%
    tidytable::pivot_longer(tidyselect::all_of(channels), names_to = ".key", values_to = ".value") %>%
    tidytable::mutate(.value = as.vector(.value), .id = factor(.id, levels = unique(.id))) %>%
    tidytable::inner_join(electrode_positions(p$data), by = ".key") %>%
    tidytable::group_by(.id) %>%
    eeg_interpolate_tbl() %>%
    suppressWarnings()

}

#' The channels with positions, as they are drawn on the head
#' @noRd
electrode_positions <- function(data) {
  .x <- .y <- .channel <- NULL
  change_coord(channels_tbl(data), "polar") %>%
    tidytable::filter(!is.na(.x), !is.na(.y)) %>%
    tidytable::select(.key = .channel, .x, .y)
}

window_topo_plot <- function(p, w, average, selected, electrodes, ncol = 2) {
  .id <- NULL
  topo <- window_topo_tbl(p, w, average)
  pieces <- w$pieces
  labels <- if (average) {
    c(all = if (nrow(pieces) > 1) {
      paste0("Mean of .id ", pieces$.id[1], " to ", pieces$.id[nrow(pieces)])
    } else {
      paste0(".id ", pieces$.id)
    })
  } else {
    stats::setNames(
      paste0(".id ", pieces$.id, ifelse(pieces$.id %in% selected, " \u2713", "")),
      pieces$.id
    )
  }
  ## all the heads share a scale centered on zero, so they can be compared
  lim <- max(abs(topo$.value), na.rm = TRUE)
  plot <- suppressMessages(
    plot_topo(topo) +
      annotate_head() +
      ggplot2::geom_contour(color = "gray40", linewidth = .3) +
      ggplot2::facet_wrap(~.id, ncol = ncol, labeller = ggplot2::as_labeller(labels)) +
      ggplot2::coord_fixed() +
      ggplot2::scale_fill_distiller(
        type = "div", palette = "RdBu", limits = c(-lim, lim), oob = scales::squish, name = NULL
      ) +
      ggplot2::theme(
        legend.position = "bottom", legend.key.width = ggplot2::unit(2, "lines"),
        strip.text = ggplot2::element_text(size = 12)
      )
  )
  if (electrodes) plot <- plot + annotate_electrodes(color = "black", size = 3)
  if (!average && any(pieces$.id %in% selected)) {
    plot <- plot + ggplot2::geom_rect(
      data = data.frame(.id = factor(intersect(pieces$.id, selected), levels = pieces$.id)),
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
      fill = NA, color = "#c0392b", linewidth = 1.5, inherit.aes = FALSE
    )
  }
  plot
}

## colors of the event types, strong enough to see behind the traces
## (Okabe and Ito's palette, without the black)
event_palette <- c("#E69F00", "#56B4E9", "#009E73", "#CC79A7", "#0072B2", "#D55E00", "#F0E442", "#999999")

topographies_plot <- function(p, labels, components, marked, electrodes, ncol = 4) {
  .ICA <- NULL
  topo <- p$topo %>%
    tidytable::filter(.ICA %in% components) %>%
    tidytable::mutate(.ICA = factor(as.character(.ICA), levels = components))
  labels <- labels[components]
  is_marked <- components %in% marked
  labels[is_marked] <- paste("\u2713", labels[is_marked])
  plot <- plot_topo(topo) +
    annotate_head() +
    ggplot2::geom_contour(color = "gray40", linewidth = .3) +
    ggplot2::facet_wrap(~.ICA, ncol = ncol, labeller = ggplot2::as_labeller(labels)) +
    ## heads stay round, whatever the size of the plot
    ggplot2::coord_fixed() +
    ggplot2::theme(legend.position = "none", strip.text = ggplot2::element_text(size = 12))
  if (electrodes) plot <- plot + annotate_electrodes(color = "black", size = 3)
  if (any(is_marked)) {
    plot <- plot + ggplot2::geom_rect(
      data = data.frame(.ICA = factor(components[is_marked], levels = components)),
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
      fill = NA, color = "#c0392b", linewidth = 1.5, inherit.aes = FALSE
    )
  }
  plot
}

#' Choices of event descriptions grouped by type, or of event types, with how
#' many events there are of each
#' @noRd
event_choices <- function(events, field = ".description") {
  .type <- .description <- n <- NULL
  if (nrow(events) == 0) {
    return(character(0))
  }
  if (field == ".type") {
    counts <- tidytable::count(events, .type) %>% tidytable::arrange(.type)
    return(stats::setNames(counts$.type, paste0(counts$.type, " (", counts$n, ")")))
  }
  counts <- tidytable::count(events, .type, .description) %>%
    tidytable::arrange(.type, .description) %>%
    tidytable::mutate(label = paste0(short_labels(.description), " (", n, ")"))
  lapply(split(counts, counts$.type), function(d) stats::setNames(d$.description, d$label))
}

#' The blinks from eeg_artif_peak() when there are, or else the first
#' artifacts, or else the first events; for types, the artifacts or else the
#' first type
#' @noRd
default_events <- function(events, field = ".description") {
  if (nrow(events) == 0) {
    return(character(0))
  }
  if (field == ".type") {
    types <- unique(events$.type)
    return(if ("artifact" %in% types) "artifact" else types[1])
  }
  descriptions <- unique(events$.description)
  peaks <- grep("^peak", descriptions, value = TRUE)
  artifacts <- unique(events$.description[events$.type == "artifact"])
  if (length(peaks) > 0) peaks else if (length(artifacts) > 0) artifacts[1] else descriptions[1]
}

#' The artifact functions describe their events as "peak_threshold=100_...",
#' only the part before the settings is shown
#' @noRd
short_description <- function(x) sub("_.*$", "", x)

#' Short descriptions, except where two different descriptions would get the
#' same one, for example peaks found with two thresholds
#' @noRd
short_labels <- function(x) {
  short <- short_description(x)
  labels <- short_description(unique(x))
  ## the short labels of more than one description
  shared <- labels[duplicated(labels)]
  ifelse(short %in% shared, x, short)
}

#' "VEOG" and "EOGV" become "V"; other names stay as they are
#' @noRd
eog_abbreviation <- function(x) {
  short <- gsub("eog", "", x, ignore.case = TRUE)
  ifelse(nchar(short) == 0, x, short)
}

#' The segments selected, and the calls to eeg_filter() that keep only them
#' or remove them
#' @noRd
segment_selection_message <- function(name, selected) {
  if (length(selected) == 0) {
    return("No segments were selected.")
  }
  ids <- paste(selected, collapse = ", ")
  paste0(
    "Segments selected: ", ids, "\n",
    "To keep only these segments: eeg_filter(", name, ", .id %in% c(", ids, "))\n",
    "To remove them: eeg_filter(", name, ", !.id %in% c(", ids, "))"
  )
}

#' The components selected, and the calls to eeg_ica_keep() that keep only
#' them or remove them
#' @noRd
ica_selection_message <- function(name, selected) {
  one_recording <- length(selected) == 1
  selected <- selected[lengths(selected) > 0]
  if (length(selected) == 0) {
    return("No components were selected.")
  }
  comps <- vapply(selected, paste, character(1), collapse = ", ")
  listed <- if (one_recording) {
    paste0("Components selected: ", comps)
  } else {
    paste0("Components selected:\n", paste0("  ", names(selected), ": ", comps, collapse = "\n"))
  }
  call <- function(sign) {
    sel <- paste0(sign, "c(", comps, ")")
    args <- if (one_recording) sel else paste0("`", names(selected), "` = ", sel, collapse = ", ")
    paste0("eeg_ica_keep(", name, ", ", args, ")")
  }
  paste0(
    listed, "\n",
    "To keep only these components: ", call(""), "\n",
    "To remove them: ", call("-")
  )
}
