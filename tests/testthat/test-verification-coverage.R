test_that("summary preserves group labels and sampled integration details", {
  set.seed(71)
  x <- matrix(rbinom(1500, 1, .5), 250)
  group <- rep(c("North", "South"), 125)
  m <- irtc.mml(x, group = group, verbose = FALSE, control = list(maxiter = 2))
  render <- function(z) paste(capture.output(summary(z)), collapse = "\n")
  expect_match(render(m), "GroupNorth")
  expect_match(render(m), "GroupSouth")
  for (qmc in c(FALSE, TRUE)) {
    s <- irtc.mml(x, verbose = FALSE,
                  control = list(snodes = 120, QMC = qmc, maxiter = 2))
    label <- if (qmc) "Quasi Monte Carlo" else "Monte Carlo"
    expect_match(render(s), paste(label, "integration with 120"))
  }
})

test_that("legacy summaries retain latent, facet and loading information", {
  set.seed(114)
  x <- matrix(sample(0:1, 600, TRUE), 100)
  m <- irtc.mml(x, verbose = FALSE, control = list(maxiter = 1))
  render <- function(z) paste(capture.output(summary(z)), collapse = "\n")
  lat <- m
  class(lat) <- c("irtc.latreg", "irtc")
  expect_match(render(lat), "irtc.latreg")
  expect_false(grepl("Item threshold parameters", render(lat)))
  # Archived objects may include facet and factor tables from older software.
  m$formulaA <- ~item
  m$resp_orig <- x
  m$xsi <- 99
  m$xsi.facets <- data.frame(item = "I1", level = 1, value = .25)
  m$PSF <- TRUE
  m$printxsi <- FALSE
  expect_match(render(m), "not estimable")
  expect_match(render(m), "pseudo facet")
  m$B.SL <- m$B.stand <- m$efa.oblimin <- matrix(c(.8, .2), 2)
  m$meas <- c(ECV = .6, omega_a = .9, omega_t = .8, omega_h = .7, omega_tot_diff = .5)
  for (kind in c("efa", "bifactor1")) {
    m$irtmodel <- kind
    txt <- render(m)
    expect_match(txt, if (kind == "efa") "Schmid Leimann" else "Bifactor Model")
    expect_match(txt, "Omega Hierarchical = 0.7", fixed = TRUE)
    expect_match(txt, "Omega Total (GY) = 0.5", fixed = TRUE)
  }
})

test_that("streaming adapters handle omitted scores and verify a refined fit", {
  set.seed(98)
  x <- matrix(sample(0:1, 1200, TRUE), 200)
  dims <- rep(1:2, 3)
  z <- IRTC:::irtc_mml_fast_proto(x, dims, Q = 9, maxiter = 2, want_eap = FALSE)
  x[, 1] <- NA_integer_
  m <- IRTC:::irtc_proto_build_object(z, dims, 2L, x)
  expect_true(all(is.na(m$person$EAP.Dim1)))
  expect_true(all(is.na(m$person$SD.EAP.Dim2)))
  expect_true(all(is.na(m$EAP.rel)))
  expect_true(all(m$person$max == 5))
  x[, 1] <- sample(0:1, nrow(x), TRUE)
  warnings <- testthat::capture_warnings(
    fit <- IRTC:::irtc_proto_run_and_build(x, dims, Q = 11, maxiter = 3,
      n_threads = 1L, fast = TRUE, burnin = 1, mass_budget = .2,
      verify_n = 200, refine = TRUE)
  )
  expect_gt(length(warnings), 0)
  expect_true(all(grepl("accuracy verification", warnings)))
  reference <- IRTC:::irtc_mml_fast_proto(x, dims, Q = 11, nodes = seq(-6, 6, length.out = 11),
    n_threads = 1L, maxiter = 3, fast = TRUE, burnin = 1,
    mass_budget = .2 / 4^min(length(warnings), 3), want_eap = TRUE)
  expect_equal(fit$deviance, reference$deviance)
  expect_equal(fit$accuracy_report$nodes_kept, reference$nodes_kept)
  expect_equal(fit$person$EAP.Dim1, reference$eap[, 1])
})

test_that("decision and diagnostic reports agree at reliability boundaries", {
  # Older fits have iteration counts but no explicit convergence flag.
  m <- list(iter = 4L, control = list(maxiter = 5L), deviance = 120,
            ic = list(Npars = 3, AIC = 126, BIC = 133.8))
  bands <- list(en = c("low (< 0.70)", "acceptable (0.70-0.80)", "good (>= 0.80)"),
                zh = c("\u504f\u4f4e", "\u53ef\u7528", "\u826f\u597d"))
  advice <- list(en = c("insights only", "be cautious", "supports both"),
                 zh = c("\u4ec5\u7528\u4e8e", "\u8c28\u614e", "\u8db3\u4ee5"))
  for (i in 1:3) {
    m$EAP.rel <- c(.69, .70, .80)[i]
    for (lang in names(bands)) {
      blocks <- IRTC:::irtc_report_diagnostics_blocks(m, NULL, lang)
      expect_match(paste(unlist(blocks), collapse = " "), bands[[lang]][i], fixed = TRUE)
      expect_match(IRTC:::irtc_decision_texts(m, NULL, lang), advice[[lang]][i], fixed = TRUE)
    }
  }
  m$EAP.rel <- NA_real_
  expect_length(IRTC:::irtc_decision_texts(m, NULL, "en"), 0L)
  m$iter <- 5L
  blocks <- IRTC:::irtc_report_diagnostics_blocks(m, NULL, "en")
  expect_match(paste(unlist(blocks), collapse = " "), "iteration limit")
})

test_that("transparency reports high weight variability and partial credit", {
  m <- list(usability = list(weights = c(1, 1, 1, 100),
    score_info = list(scored_items = c("I1", "I2", "I3"), partial_items = c("I1", "I3"))))
  text <- function(lang) {
    blocks <- IRTC:::irtc_report_transparency_blocks(m, lang)
    paste(unlist(blocks), collapse = " ")
  }
  expect_match(text("en"), "large weight variability")
  expect_match(text("zh"), "\u6743\u91cd\u53d8\u5f02\u8f83\u5927")
  expect_match(text("en"), "2 with partial credit (I1, I3)", fixed = TRUE)
  expect_match(text("zh"), "I1\u3001I3")
})
