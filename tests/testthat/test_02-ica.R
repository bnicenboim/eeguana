library(eeguana)
set.seed(123)
options(eeguana.verbose = FALSE)

data <- eeguana:::data_no_blinks
data_blinks <- eeguana:::data_blinks
data_blinks_more <- eeguana:::data_blinks_2
data_more <- eeguana:::data_no_blinks_2

data_blinks_more_NA <- data_blinks_more
data_blinks_more_NA$.signal[1, ]$Fz <- NA_real_
data_blinks_more_NA$.signal[5, ]$Cz <- NA_real_

# library(ggplot2)
# plot(data_blinks)
# xx <- eeg_artif_peak(data_blinks,threshold = .3)
# plot(xx) +annotate_events()

m <- structure(c(
  -1.316038587729, -0.325231960551256, 3.97869823946626,
  -0.122103882193917, -0.0556199678365175, 1.02305178660224, -2.4335067665471,
  1.90720205416033, -0.116728090380369
), .Dim = c(3L, 3L))


data_fast_ICA <- eeg_ica(
  .data = data_blinks, .method = fast_ICA,
  .config = list(w.init = m)
)
data_fast_ICA2 <- eeg_ica(
  .data = data_blinks %>%
    dplyr::mutate(XEOG = channel_dbl(rnorm(nsamples(data_blinks)))),
  -XEOG, .method = fast_ICA,
  .config = list(w.init = m)
)

if (0) {
  # check visually that it works fine
  eeg_ica_show(data_fast_ICA, ICA1, ICA2, ICA3) %>% plot() # ICA3 is blinks
  data_fast_ICA %>% plot()
  data_no_blinks <- data_fast_ICA %>% eeg_ica_keep(-ICA3)
  data_no_blinks %>% plot()
  bind(
    data_no_blinks %>% dplyr::mutate(ICA = "yes") %>% as_eeg_lst(),
    data_blinks %>% dplyr::mutate(ICA = "no")
  ) %>%
    ggplot2::ggplot(ggplot2::aes(x = .time, y = .value)) +
    ggplot2::geom_line(ggplot2::aes(color = ICA, alpha = .5))
}

test_that("ica summaries", {
  expect_snapshot(eeg_ica_summary_tbl(data_fast_ICA, "Fz"))
  expect_snapshot(eeg_ica_summary_tbl(data_fast_ICA2))
})

test_that("the summaries and the plots work when .recording is a number", {
  data_num <- eeg_ica(eeg_mutate(data_blinks, .recording = 1), .method = fast_ICA, .config = list(w.init = m))
  summ_num <- eeg_ica_summary_tbl(data_num, "Fz")
  summ_chr <- eeg_ica_summary_tbl(data_fast_ICA, "Fz")
  expect_type(summ_num$.recording, "double")
  expect_equal(summ_num[, -".recording"], summ_chr[, -".recording"])
  ## the plots need electrode positions and EOG channels
  faces_num <- suppressWarnings(eeg_ica(eeg_mutate(data_faces_10_trials, .recording = 1),
    -EOGH, -EOGV, -M1, -M2,
    .method = fast_ICA, .config = list(maxit = 10)
  ))
  expect_no_error(plot_components(faces_num))
  expect_no_error(suppressWarnings(eeguana:::plot_ica(faces_num)))
})

test_that("eeg_filter() keeps the ICA when .recording is a number", {
  ## a number that is not the position of the recording
  rec_num <- 2
  data_num <- eeg_ica(eeg_mutate(data_blinks, .recording = rec_num), .method = fast_ICA, .config = list(w.init = m))
  filtered <- eeg_filter(data_num, .recording == rec_num)
  expect_equal(filtered$.ica, data_num$.ica)
  expect_equal(component_names(filtered), component_names(data_num))
})

test_that("eeg_bind() warns that it drops the ICAs", {
  expect_warning(bound <- eeg_bind(data_fast_ICA, data_blinks), "The ICAs are dropped")
  expect_s3_class(bound, "eeg_lst", exact = TRUE)
})

test_that("the ICA functions say when the ICA no longer matches the data", {
  expect_error(
    eeg_ica_show(eeg_mutate(data_fast_ICA, .recording = "renamed"), ICA1),
    "without an ICA: renamed"
  )
  expect_error(eeg_ica_show(eeg_rename(data_fast_ICA, renamed = Fz), ICA1), "not in the data: Fz")
  expect_error(eeg_ica_keep(eeg_select(data_fast_ICA, -Fz), -ICA1), "not in the data: Fz")
  ## eeg_filter() does not use the channels of the ICA
  expect_no_error(eeg_filter(eeg_select(data_fast_ICA, -Fz), .sample > 0))
  expect_error(eeg_filter(eeg_mutate(data_fast_ICA, .recording = "renamed"), .sample > 0), "without an ICA")
  ## XEOG was not part of the ICA
  expect_no_error(eeg_ica_show(eeg_select(data_fast_ICA2, -XEOG), ICA1))
})

test_that("eeg_ica() names the recordings without complete samples", {
  rec_na <- "recording1"
  one_na <- eeg_mutate(data_blinks_more, Fz = ifelse(.recording == rec_na, NA, Fz))
  expect_error(eeg_ica(one_na, .method = fast_ICA), paste("No complete samples.*", rec_na))
  expect_error(
    eeg_ica(eeg_mutate(one_na, .recording = factor(.recording)), .method = fast_ICA),
    paste("No complete samples.*", rec_na)
  )
})

test_that("eeg_ica_cor_tbl() works with a channel called eog", {
  named_eog <- eeg_rename(data_fast_ICA2, eog = XEOG)
  expect_equal(eeg_ica_cor_tbl(named_eog)$cor, eeg_ica_cor_tbl(data_fast_ICA2)$cor)
})

test_that("the ICA functions work without a recording name", {
  faces_na <- data_faces_10_trials
  faces_na$.segments <- data.table::copy(faces_na$.segments)[, .recording := NA_character_]
  ica_na <- suppressWarnings(eeg_ica(faces_na, -EOGH, -EOGV, -M1, -M2,
    .method = fast_ICA, .config = list(maxit = 10)
  ))
  expect_equal(eeg_filter(ica_na, .sample > 0)$.ica, ica_na$.ica)
  expect_equal(eeg_ica_var_tbl(ica_na)$.ICA |> sort(), sort(component_names(ica_na)))
  expect_no_error(plot_components(ica_na))
  expect_no_error(suppressWarnings(eeguana:::plot_ica(ica_na)))
  rec <- names(ica_na$.ica)
  expect_equal(eeguana:::browse_ica_prep(ica_na, rec)$data$.signal, ica_na$.signal)
  expect_equal(eeguana:::browse_eeg_prep(faces_na, rec)$data$.signal, faces_na$.signal)
})

test_that("without EOG channels, the summaries say so and plot_ica() uses its eog channels", {
  ## data_blinks has no channel named like EOG
  expect_error(eeg_ica_summary_tbl(data_fast_ICA), "No EOG channel found")
  expect_error(eeg_ica_cor_tbl(data_fast_ICA), "No EOG channel found")
  faces_no_eog <- suppressWarnings(eeg_ica(
    eeg_select(data_faces_10_trials, -EOGH, -EOGV), -M1, -M2,
    .method = fast_ICA, .config = list(maxit = 10)
  ))
  expect_error(suppressWarnings(eeguana:::plot_ica(faces_no_eog)), "No EOG channel found")
  expect_no_error(suppressWarnings(eeguana:::plot_ica(faces_no_eog, eog = "Fp1")))
})



test_that("different implementations aren't too different", {
  ## initial matrix to have deterministic ICA mixing and unmixing matrices here:
  recover_fast_ICA <- data_fast_ICA %>%
    eeg_ica_show(ICA1, ICA2, ICA3) %>%
    dplyr::select(ICA1, ICA2, ICA3) %>%
    signal_tbl() %>%
    .[, .(alpha = scale(ICA1), noise = -scale(ICA2), blink = -scale(ICA3))] %>%
    as.matrix()


  ## mixed <- data_blinks$.signal[,-c(".id",".sample")] %>% as.matrix()
  ## fICA::adapt_fICA(mixed)
  ## out <- fICA::fICA(mixed)
  ## S <- out$S %>% data.table::as.data.table() %>%
  ##   data.table::melt(measure=1:3)
  ## S[,sample := 1:.N , by = "variable"][]

  ##   ggplot(S, aes(x = sample, y= value)) +
  ##     facet_wrap(.~variable, ncol =1) +
  ##     geom_line()

  data_adapt_fast_ICA <- eeg_ica(data_blinks, .method = adapt_fast_ICA)
  recover_adapt_fast_ICA <- data_adapt_fast_ICA %>%
    eeg_ica_show(ICA1, ICA2, ICA3) %>%
    dplyr::select(ICA3, ICA2, ICA1) %>%
    signal_tbl() %>%
    .[, .(alpha = -scale(ICA1), noise = scale(ICA3), blink = scale(ICA2))] %>%
    as.matrix()

  data_fast_ICA2 <- eeg_ica(data_blinks,
    .method = fast_ICA2,
    .config = list(init = m)
  )
  recover_fast_ICA2 <- data_fast_ICA2 %>%
    eeg_ica_show(ICA1, ICA2, ICA3) %>%
    dplyr::select(ICA1, ICA2, ICA3) %>%
    signal_tbl() %>%
    .[, .(alpha = scale(ICA2), noise = scale(ICA3), blink = scale(ICA1))] %>%
    as.matrix()

  true_comps <- scale(eeguana:::true_comps) %>%
    c() %>%
    matrix(ncol = 3)
  if (0) {
    ##  check how they look
    colnames(recover_fast_ICA2) <- c("alpha","noise","blink")
    rICA <- recover_fast_ICA2%>%
      data.table::as.data.table() %>%
      data.table::melt(measure = 1:3)
    rICA[, sample := 1:.N, by = "variable"][,type :="rICA"]
    
    colnames(recover_adapt_fast_ICA) <- c("alpha","noise","blink")
   rICA <- recover_adapt_fast_ICA%>%
      data.table::as.data.table() %>%
      data.table::melt(measure = 1:3)
   rICA[, sample := 1:.N, by = "variable"][,type :="rICA"]
   
    colnames(true_comps) <- c("alpha","noise","blink")
    S <- true_comps %>%
      data.table::as.data.table() %>%
      data.table::melt(measure = 1:3)
    S[, sample := 1:.N, by = "variable"][,type:= "true"]
    
    
    ggplot2::ggplot(rbind(S,rICA), ggplot2::aes(x = sample, y = value, color = type)) +
      ggplot2::facet_wrap(. ~ variable, ncol = 1) +
      ggplot2::geom_line()
  }
  expect_equal(true_comps, recover_fast_ICA, tolerance = .1, ignore_attr = TRUE)
  expect_equal(true_comps, recover_fast_ICA2, tolerance = .15, ignore_attr = TRUE)
  expect_equal(true_comps, recover_adapt_fast_ICA, tolerance = .1, ignore_attr = TRUE)
})

test_that("warns if problems", {
  expect_warning(eeg_ica(data_blinks, .method = fast_ICA, .config = list(maxit = 2)))
  ## TODO TRY TO produce non convergencies
  ## expect_warning(eeg_ica(data_blinks, .method = adapt_fast_ICA, .config=list(eps = 1e-12, maxiter =1)))
  ## expect_warning(eeg_ica(data_blinks, .method = fast_ICA2, .config=list(eps = 1e-12, maxiter =1)))
})


test_that("summaries work", {
  data_rec_default <- data_fast_ICA %>% eeg_ica_keep(ICA1, ICA2, ICA3)
  ica1 <- eeg_ica_show(data_fast_ICA, ICA1)
  ica2 <- eeg_ica_show(data_fast_ICA, ICA1, ICA2, ICA3)

  expect_snapshot(eeg_ica_cor_tbl(data_fast_ICA, tidyselect::all_of(c("Fz", "Cz"))))
  expect_snapshot(eeg_ica_var_tbl(data_fast_ICA))
  expect_equal(ncomponents(data_fast_ICA), 3)
  expect_equal(component_names(data_fast_ICA), c("ICA1", "ICA2", "ICA3"))
  expect_equal(channel_ica_names(data_fast_ICA), c("Fz", "Cz", "Pz"))
})

test_that("ica is a reversible", {
  data_rec <- data_fast_ICA %>%
    eeg_ica_keep(ICA1, ICA2, ICA3)

  data_ica_m <- eeg_ica(data_blinks, .method = adapt_fast_ICA)
  data_rec_m <- data_ica_m %>%
    eeg_ica_keep(ICA1, ICA2, ICA3)

  data_ica_Fz <- eeg_ica(data_blinks, -Fz, .method = fast_ICA)
  data_rec_Fz <- data_ica_Fz %>%
    eeg_ica_keep(ICA1, ICA2)
  ica1 <- eeg_ica_show(data_fast_ICA, ICA1)
  data_rec_default <- data_fast_ICA %>% eeg_ica_keep(ICA1, ICA2, ICA3)
  expect_equal(data_blinks, as_eeg_lst(data_rec_default))
  expect_equal(data_blinks, as_eeg_lst(data_blinks))
  expect_equal(data_blinks$.signal, data_rec_default$.signal)
  expect_equal(data_blinks$.signal, data_rec$.signal)
  expect_equal(data_blinks$.signal, data_rec_m$.signal)
  expect_equal(data_blinks$.signal, data_rec_Fz$.signal)
  expect_true(is_component_dbl(ica1$.signal[[6]]))
})


#data_fast_ICA %>% eeg_ica_keep(ICA2,ICA3) %>% plot()
#data_fast_ICA %>% eeg_ica_show(ICA1,ICA2, ICA3) %>% plot()
data_no_blinks <- data_fast_ICA %>% eeg_ica_keep(-ICA3)
data_blinks_ref <- dplyr::mutate(data_blinks, R = channel_dbl(0))
data_ica_default_ref <- eeg_ica(data_blinks_ref, -R, .config = list(w.init = m))
## eeg_ica_show(data_ica_default_ref, ICA1, ICA2, ICA3) %>% plot()
data_no_blinks_ref <- data_ica_default_ref %>% eeg_ica_keep(-ICA3)
test_that("ica can remove blinks", {
  expect_equal(data$.signal, data_no_blinks$.signal, tolerance = .3)
  expect_equal(data$.signal, data_no_blinks_ref$.signal[, -6], tolerance = .3)
})



data_ica_2participants <- data_blinks_more %>%
  eeg_ica(.method = fast_ICA, .config = list(w.init = m))

if(0){
data_ica_2participants %>%
  eeg_ica_show(ICA1:ICA3) %>%
  dplyr::select(ICA1:ICA3) %>%
  plot() + ggplot2::facet_wrap(.recording~.key)
}

data_ica_2participants_keepall <- eeg_ica_keep(data_ica_2participants, ICA1, ICA2, ICA3)

# keeps everything also:
data_ica_2participants_exFz <- eeg_ica(data_blinks_more, -Fz, .method = fast_ICA) %>%
  eeg_ica_keep(ICA1, ICA2)

data_blinks_more_no_blinks <- data_ica_2participants %>%
  eeg_ica_keep(recording1 = -ICA3, recording2 = -ICA3)

data_ica_p2 <- data_ica_2participants %>%
  dplyr::filter(.recording != "recording1") %>%
  eeg_ica_keep(-ICA3)


data_ica_p2_filtered <- data_blinks_more %>%
  dplyr::filter(.recording != "recording1") %>%
  eeg_ica(.method = fast_ICA, .config = list(w.init = m)) %>%
  eeg_ica_keep(-ICA3)


test_that("ica grouped works", {
  expect_equal(data_blinks_more$.signal, data_ica_2participants_keepall$.signal)
  expect_equal(data_blinks_more$.signal, data_ica_2participants_exFz$.signal)
  expect_equal(data_more$.signal, data_blinks_more_no_blinks$.signal, tolerance = .35)
  expect_equal(eeg_filter(data_more, .recording == "recording2")$.signal, data_ica_p2$.signal,
    tolerance = .35
  )
  expect_equal(signal_tbl(data_ica_p2), signal_tbl(data_ica_p2_filtered), tolerance = .15)
  expect_equal(segments_tbl(data_ica_p2), segments_tbl(data_ica_p2_filtered), tolerance = .15)
})

data_ica_b_m_NA <- data_blinks_more_NA %>% eeg_ica()
# data_ica_b_m_NA %>% eeg_ica_show(ICA1, ICA2, ICA3)
data_b_m_rec_NA <- eeg_ica_keep(data_ica_b_m_NA, ICA1:ICA3)

test_that("ica with NAs is a reversible", {
  expect_equal(
    dplyr::filter(data_blinks_more_NA, !(.id == 1 & .sample == 1 | .sample == 5))$.signal,
    dplyr::filter(data_b_m_rec_NA, !(.id == 1 & .sample == 1 | .sample == 5))$.signal
  )
})

test_that("other functions work correctly in the eeg_ica_lst", {
  ## TODO take care of changes in channel names
  ## expect_error(channels_tbl(data_ica_default) <- channels_tbl(data_ica_default) %>% dplyr::mutate(.channel = paste(.channel, "1")))
  expect_error(dplyr::select(data_fast_ICA, -Fz) %>% eeg_ica_keep(ICA1, ICA2, ICA3)) # TODO, better error
  expect_equal(class(as_eeg_lst(data_fast_ICA)), "eeg_lst")
})


## eeg_ica_var_tbl() computes the variance explained from the covariance
## matrix of the channels. These tests check it against its definition, and
## check two properties that do not depend on how it is computed. The fit on
## data_blinks_more has two recordings, each with its own ICA.
data_fast_ICA_more <- eeg_ica(data_blinks_more,
  .method = fast_ICA,
  .config = list(w.init = m)
)

test_that("eeg_ica_cor_tbl() correlates within each recording", {
  expected <- data.table::rbindlist(lapply(names(data_fast_ICA_more$.ica), function(rec) {
    eeg_ica_cor_tbl(eeg_filter(data_fast_ICA_more, .recording == !!rec), Fz)
  }))
  expect_equal(eeg_ica_cor_tbl(data_fast_ICA_more, Fz), expected)
  expect_no_error(eeg_ica_summary_tbl(data_fast_ICA_more, Fz))
})

test_that("eeg_ica_show() and eeg_ica_keep() work when the segments of the recordings alternate", {
  alternating <- data_blinks_more
  alternating$.segments <- data.table::copy(alternating$.segments)[
    , .recording := rep(c("recording1", "recording2"), length.out = .N)
  ]
  ica_alt <- eeg_ica(alternating, .method = fast_ICA, .config = list(w.init = m))
  shown <- eeg_ica_show(ica_alt, ICA1)
  kept <- eeg_ica_keep(ica_alt, -ICA1)
  for (rec in names(ica_alt$.ica)) {
    one <- eeg_filter(ica_alt, .recording == !!rec)
    expect_equal(eeg_filter(shown, .recording == !!rec)$.signal, eeg_ica_show(one, ICA1)$.signal)
    expect_equal(eeg_filter(kept, .recording == !!rec)$.signal, eeg_ica_keep(one, -ICA1)$.signal)
  }
})

test_that("eeg_ica_var_tbl() matches keeping each component with eeg_ica_keep()", {
  ## the definition: keep one component, subtract the reconstruction from
  ## the channels, and compare the variance of what is left with the
  ## variance of the channels, where the variance of several channels is the
  ## mean of their variances (as in EEGLAB's eeg_pvaf())
  chs <- channel_ica_names(data_fast_ICA_more)
  recs <- names(data_fast_ICA_more$.ica)
  expected <- do.call(rbind, lapply(recs, function(rec) {
    one <- eeg_filter(data_fast_ICA_more, .recording == !!rec)
    X <- as.matrix(one$.signal[, chs, with = FALSE])
    do.call(rbind, lapply(component_names(one), function(comp) {
      kept <- eeg_ica_keep(one, tidyselect::all_of(comp))
      R <- X - as.matrix(kept$.signal[, chs, with = FALSE])
      data.frame(
        .recording = rec, .ICA = comp,
        var = 1 - mean(apply(R, 2, stats::var)) / mean(apply(X, 2, stats::var))
      )
    }))
  }))
  obtained <- as.data.frame(eeg_ica_var_tbl(data_fast_ICA_more))
  expected <- expected[order(expected$.recording, -expected$var), ]
  rownames(expected) <- NULL
  expect_equal(obtained, expected, tolerance = 1e-10)
  ## each recording has its own values
  expect_false(isTRUE(all.equal(
    obtained$var[obtained$.recording == "recording1"],
    obtained$var[obtained$.recording == "recording2"]
  )))
})

test_that("eeg_ica_var_tbl() stays accurate with rank-deficient channels", {
  ## the channels of data_faces_10_trials, without EOG and mastoids, are
  ## almost collinear; the unmixing weights are then large, and computing the
  ## variances from the covariance of the channels lost digits
  set.seed(1)
  ica <- suppressWarnings(eeg_ica(data_faces_10_trials, -EOGH, -EOGV, -M1, -M2,
    .method = fast_ICA, .config = list(maxit = 10)
  ))
  chs <- channel_ica_names(ica)
  X <- as.matrix(ica$.signal[, chs, with = FALSE])
  expect_gt(kappa(stats::var(X)), 1e12)
  expected <- vapply(component_names(ica), function(comp) {
    kept <- eeg_ica_keep(ica, tidyselect::all_of(comp))
    R <- X - as.matrix(kept$.signal[, chs, with = FALSE])
    1 - mean(apply(R, 2, stats::var)) / mean(apply(X, 2, stats::var))
  }, numeric(1))
  obtained <- eeg_ica_var_tbl(ica)
  expect_equal(obtained$var, unname(expected[obtained$.ICA]), tolerance = 1e-9)
})

test_that("the variance explained by uncorrelated components sums to one", {
  ## fastICA whitens the data, so the components are uncorrelated in the
  ## data the ICA was fitted on, and the variance they explain adds up
  sums <- tapply(
    eeg_ica_var_tbl(data_fast_ICA_more)$var,
    eeg_ica_var_tbl(data_fast_ICA_more)$.recording, sum
  )
  expect_equal(as.vector(sums), c(1, 1), tolerance = 1e-10)
})

test_that("an offset in a channel does not change the variance explained", {
  shifted <- data_fast_ICA_more
  shifted$.signal <- data.table::copy(shifted$.signal)
  shifted$.signal[, Fz := Fz + 100]
  expect_equal(
    eeg_ica_var_tbl(shifted),
    eeg_ica_var_tbl(data_fast_ICA_more),
    tolerance = 1e-10
  )
})

test_that("eeg_ica() with .decim estimates on every n-th sample and applies to all", {
  rows_seen <- NULL
  spy <- function(X, ...) {
    rows_seen <<- nrow(X)
    fast_ICA(X, ...)
  }
  thinned <- eeg_ica(data_blinks, .method = spy, .config = list(w.init = m), .decim = 2)
  expect_equal(rows_seen, ceiling(nsamples(data_blinks) / 2))
  expect_equal(dim(thinned$.ica[[1]]$unmixing_matrix), dim(data_fast_ICA$.ica[[1]]$unmixing_matrix))
  full <- eeg_ica_show(data_fast_ICA, ICA1, ICA2, ICA3)$.signal[, .(ICA1, ICA2, ICA3)]
  thin <- eeg_ica_show(thinned, ICA1, ICA2, ICA3)$.signal[, .(ICA1, ICA2, ICA3)]
  best_match <- apply(abs(stats::cor(as.matrix(full), as.matrix(thin))), 1, max)
  expect_true(all(best_match > .9))
  expect_error(eeg_ica(data_blinks, .decim = 0), "whole number")
  expect_error(eeg_ica(data_blinks, .decim = 1.5), "whole number")
  expect_error(eeg_ica(data_blinks, .decim = Inf), "whole number")
  expect_error(eeg_ica(data_blinks, .decim = "2"), "whole number")
})
