# Structural demand models (papers/structural_exploration.tex), estimated on the choices.
# Reads inputs/analysis_sample.csv, the choice-set JSON and raw/listing_attributes.csv (public listing
# data); writes coefficients, standard errors, log-likelihoods and counts to
# outputs/values/values_05_structural.tex and diagnostics to outputs/log_05_structural.txt.
#
# Notation. eligible = the listing is one the preferred-partner badge goes on (would_be_cued);
# visible = the badge is shown that weekend (cued_weekend); cue = eligible x visible.
#   A1  conditional logit: city x cluster fixed effects + eligible + cue
#   A2  = A1 with random cluster tastes alpha_{subject,city,k} ~ N(mu_{city,k}, sigma^2)
#   A3  = A1 with a subject-specific cue effect beta_i ~ N(beta, sigma_cue^2), one draw per subject
#   A4  = A2 with the same subject-specific cue effect (random cluster tastes and random cue)
#   B1  conditional logit on listing characteristics: price (weekend-specific), apartment, stars, review score,
#       log review count, location score, distance to centre, free cancellation (+ missing-value flags),
#       eligible, cue
#   B2  = B1 with a normal random coefficient on price only, drawn per subject
#   C1  conditional logit with product (listing) fixed effects + price + cue (eligible is absorbed by the FE)
#   C2  = C1 with a normal random coefficient on price only, drawn per subject
#   D1  conditional logit with the cue only (no eligible term, no other control)
#   D2  conditional logit with eligible + cue (the structural counterpart of the paper's reduced-form H1 logit)
# D1 and D2 are compared with the reduced form (share of choices going to an eligible listing, visible vs hidden).
# All standard errors are robust, clustered by subject (sandwich from the analytic scores).
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(readr))
suppressPackageStartupMessages(library(survival))

VALUES <- new_values_file("05_structural")
N_DRAWS <- 200
set.seed(20261209)

# Diagnostics go to the console and to outputs/log_05_structural.txt (aggregates only: safe to sync).
LOGFILE <- file.path(OUTPUT_DIR, "log_05_structural.txt")
cat("", file = LOGFILE)
say <- function(...) { m <- paste0(...); message(m); cat(m, "\n", file = LOGFILE, append = TRUE) }
say("05_structural.R run at ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "; R ", getRversion(), "; N_DRAWS = ", N_DRAWS)

# Data preparation and the logit / mixed-logit estimator are shared with 06_welfare.R.
source(file.path(CODE_DIR, "analysis", "structural_lib.R"), local = TRUE, encoding = "UTF-8")

# Validation of our logit code against survival::clogit (same likelihood when there are no random terms).
check_clogit <- function(label, X, f, d) {
  r <- tryCatch(clogit(d$y ~ X + strata(d$set), cluster = d$subject, method = "efron"), error = function(e) NULL)
  if (is.null(r)) { say("  [", label, "] clogit cross-check failed to run"); return(invisible()) }
  say("  [", label, "] cross-check vs survival::clogit: max |coef diff| ", sprintf("%.2e", max(abs(unname(coef(r)) - unname(f$est)))),
      ", max |robust SE diff| ", sprintf("%.2e", max(abs(sqrt(diag(vcov(r))) - unname(f$se)))))
}

# --- Writing results -------------------------------------------------------------
# Names: Struct<Model><Param>[Se|Pval]; letters only. Product fixed effects (fe_*) are not written.
city_tag <- c("arcachon" = "Arcachon", "la-ciotat" = "LaCiotat", "le-treport" = "LeTreport", "sete" = "Sete")
num_tag <- c("One", "Two", "Three", "Four", "Five", "Six")
param_tag <- function(p) {
  if (grepl("^sd_", p)) return(paste0("Sd", param_tag(sub("^sd_", "", p))))
  if (grepl("^cc", p)) { x <- strsplit(sub("^cc", "", p), "_")[[1]]; return(paste0("Cluster", num_tag[as.integer(x[2])], city_tag[[x[1]]])) }
  switch(p, cue = "Cue", eligible = "Eligible", price = "Price", apartment = "Apartment", cluster = "Cluster",
         stars = "Stars", review_score = "ReviewScore", lreviews = "LogReviews", location_score = "Location",
         distance = "Distance", free_cancel = "FreeCancel", na_stars = "NaStars", na_review = "NaReview",
         na_location = "NaLocation", na_distance = "NaDistance", stop("no tag for ", p))
}
SUMMARY <- list()
write_model <- function(model, f, n_sets, n_subj, n_rows, se_type = "robust SE clustered by subject") {
  est <- f$est; se <- f$se
  say("--- ", model, " (", se_type, "): logLik ", sprintf("%.1f", f$ll), ", ", n_sets, " choice sets, ", n_rows, " listing rows, ", n_subj, " subjects")
  tab <- data.frame(est = est, se = se, z = est / se, p = ifelse(grepl("^sd_", names(est)), NA, 2 * pnorm(-abs(est / se))))
  shown <- tab[!grepl("^fe_", rownames(tab)), ]
  if (any(grepl("^fe_", rownames(tab)))) say("   (", sum(grepl("^fe_", rownames(tab))), " product fixed effects not shown)")
  say(paste(capture.output(print(round(shown, 3))), collapse = "\n"))
  SUMMARY[[model]] <<- c(tab["cue", ], ll = f$ll)
  for (p in names(est)[!grepl("^fe_", names(est))]) {
    nm <- paste0("Struct", model, param_tag(p))
    write_tex_value(nm, est[[p]], fmt = "%.3f", file = VALUES)
    write_tex_value(paste0(nm, "Se"), se[[p]], fmt = "%.3f", file = VALUES)
    if (!grepl("^sd_", p)) write_pvalue_pair(paste0(nm, "Pval"), 2 * pnorm(-abs(est[[p]] / se[[p]])), file = VALUES)
  }
  write_tex_value(paste0("Struct", model, "LogLik"), f$ll, fmt = "%.1f", file = VALUES)
  write_tex_value(paste0("Struct", model, "NSets"), n_sets, fmt = "%d", file = VALUES)
  write_tex_value(paste0("Struct", model, "NSubjects"), n_subj, fmt = "%d", file = VALUES)
  write_tex_value(paste0("Struct", model, "NRows"), n_rows, fmt = "%d", file = VALUES)
}
# Willingness to pay for the visible cue, euros: -100 * beta_cue / beta_price (delta-method SE).
write_wtp <- function(model, f) {
  est <- f$est; V <- f$Vb
  g <- c(price = 100 * est[["cue"]] / est[["price"]]^2, cue = -100 / est[["price"]])
  w <- c(-100 * est[["cue"]] / est[["price"]], sqrt(drop(t(g) %*% V[names(g), names(g)] %*% g)))
  say("   WTP for the visible cue (", model, "): ", sprintf("%.1f", w[1]), " euros (SE ", sprintf("%.1f", w[2]), ")")
  write_tex_value(paste0("Struct", model, "WtpCue"), w[1], fmt = "%.1f", file = VALUES)
  write_tex_value(paste0("Struct", model, "WtpCueSe"), w[2], fmt = "%.1f", file = VALUES)
}

# --- A1 / A2: city x cluster tastes ----------------------------------------------
# Cluster 1 of each city is the reference (set-level constants drop out of a conditional logit).
cc_free <- levels(d$cc)[!grepl("_1$", levels(d$cc))]
Xcc <- sapply(cc_free, function(l) as.integer(d$cc == l)); colnames(Xcc) <- paste0("cc", cc_free)
XA <- drop_constant(cbind(Xcc, eligible = d$eligible, cue = d$cue), "A")
a1 <- fit_logit(XA, list(), d$y, d$set, d$subject, d$subject, rep(0, ncol(XA)), "A1")
check_clogit("A1", XA, a1, d)
write_model("AOne", a1, n_sets, n_subj, nrow(d))
# alpha_{i,city,k} ~ N(mu_{city,k}, sigma^2), mu_{city,1} = 0, one sigma for all: one draw per subject x city x cluster,
# fixed over the subject's weekends in that city.
a2 <- fit_logit(XA, list(cluster = unit_draws(paste(d$subject, d$city, d$cluster))), d$y, d$set,
                paste(d$subject, d$city), d$subject, a1$est, "A2")
write_model("ATwo", a2, n_sets, n_subj, nrow(d))

# A3 / A4: the cue effect varies across subjects, beta_i = beta + sigma_cue * z_i, z_i ~ N(0,1), constant for a subject.
# Identified by how a subject's choices respond to the badge across that subject's weekends.
cue_draws <- d$cue * unit_draws(d$subject)
a3 <- fit_logit(XA, list(cue = cue_draws), d$y, d$set, d$subject, d$subject, a1$est, "A3")
write_model("AThree", a3, n_sets, n_subj, nrow(d))
say("   A3: share of subjects with a positive cue effect, Phi(beta/sigma) = ", sprintf("%.2f", pnorm(a3$est[["cue"]] / a3$est[["sd_cue"]])),
    "; LR statistic against A1 ", sprintf("%.2f", 2 * (a3$ll - a1$ll)), " (sigma on the boundary: compare with 0.5 * chi2(1), 5% critical value 2.71)")
a4 <- fit_logit(XA, list(cluster = unit_draws(paste(d$subject, d$city, d$cluster)), cue = cue_draws), d$y, d$set,
                d$subject, d$subject, a1$est, "A4")
write_model("AFour", a4, n_sets, n_subj, nrow(d))
say("   A4: share of subjects with a positive cue effect ", sprintf("%.2f", pnorm(a4$est[["cue"]] / a4$est[["sd_cue"]])),
    "; LR statistic against A2 (approximate, A2 uses a different simulation unit) ", sprintf("%.2f", 2 * (a4$ll - a2$ll)))

# --- B1 / B2: listing characteristics, random price only ----------------------------
XB <- drop_constant(cbind(price = d$price, apartment = d$apartment, stars = d$stars, review_score = d$review_score,
                          lreviews = d$lreviews, location_score = d$location_score, distance = d$distance,
                          free_cancel = d$free_cancel, na_stars = d$na_stars, na_review = d$na_review,
                          na_location = d$na_location, na_distance = d$na_distance,
                          eligible = d$eligible, cue = d$cue), "B")
b1 <- fit_logit(XB, list(), d$y, d$set, d$subject, d$subject, rep(0, ncol(XB)), "B1")
check_clogit("B1", XB, b1, d)
write_model("BOne", b1, n_sets, n_subj, nrow(d)); write_wtp("BOne", b1)
b2 <- fit_logit(XB, list(price = d$price * unit_draws(d$subject)), d$y, d$set, d$subject, d$subject, b1$est, "B2")
write_model("BTwo", b2, n_sets, n_subj, nrow(d)); write_wtp("BTwo", b2)

# --- C1 / C2: product fixed effects ---------------------------------------------------
# A listing never chosen has a product effect of -infinity: it is dropped from the choice sets (conditional on the
# outcomes this changes no probability). Listings always chosen when shown get a small ridge penalty.
# eligible is a property of the listing, so the product effects absorb it; price varies by weekend, so it is kept.
dC <- d %>% group_by(prod) %>% filter(sum(y) >= 1) %>% ungroup()
always <- dC %>% group_by(prod) %>% summarise(all = all(y == 1), .groups = "drop") %>% filter(all) %>% nrow()
price_varies <- any(tapply(dC$price, dC$prod, sd) > 1e-9, na.rm = TRUE)
say("C: ", n_distinct(d$prod) - n_distinct(dC$prod), " never-chosen listings dropped (", nrow(d) - nrow(dC), " rows); ",
    n_distinct(dC$prod), " product effects; ", always, " listings chosen every time they are shown (ridge penalty); eligible constant within listing: ",
    all(tapply(dC$eligible, dC$prod, function(x) length(unique(x)) == 1)), "; price varies within listing: ", price_varies)
ps <- d %>% group_by(prod) %>% summarise(sub = any(is_sub %in% TRUE), chosen = sum(y), shown = n(), .groups = "drop")
say("Substitutes: ", sum(ps$sub), " listings, shown ", sum(ps$shown[ps$sub]), " times in all, chosen ", sum(ps$chosen[ps$sub]),
    " times; shown exactly once: ", sum(ps$sub & ps$shown == 1), " (chosen: ", sum(ps$sub & ps$shown == 1 & ps$chosen == 1), ")")
say("All listings by times shown (1, 2-5, 6-20, >20): ", paste(table(cut(ps$shown, c(0, 1, 5, 20, Inf))), collapse = " / "),
    "; shown once and chosen (their choice set is rationalised by the product effect): ", sum(ps$shown == 1 & ps$chosen == 1),
    "; shown at most 5 times: ", sum(ps$shown <= 5), " listings, ", sum(ps$shown[ps$shown <= 5]), " rows")
say("Listings in the sample: ", sum(!ps$sub), " from the original choice sets, ", sum(ps$sub), " substitutes (ever shown as a substitute); never chosen: ",
    sum(!ps$sub & ps$chosen == 0), " original, ", sum(ps$sub & ps$chosen == 0), " substitutes")
prods <- sort(unique(dC$prod))
Xfe <- sapply(prods[-1], function(l) as.integer(dC$prod == l)); colnames(Xfe) <- paste0("fe_", seq_along(prods[-1]))
XC <- cbind(Xfe, if (price_varies) cbind(price = dC$price), cue = dC$cue)
nC_sets <- n_distinct(dC$set); nC_subj <- n_distinct(dC$subject)
c1 <- fit_logit(XC, list(), dC$y, dC$set, dC$subject, dC$subject, rep(0, ncol(XC)), "C1")
write_model("COne", c1, nC_sets, nC_subj, nrow(dC))
c2 <- fit_logit(XC, list(price = dC$price * unit_draws(dC$subject)), dC$y, dC$set, dC$subject, dC$subject, c1$est, "C2")
write_model("CTwo", c2, nC_sets, nC_subj, nrow(dC))

# --- D1 / D2: cue only, and the reduced form it maps to ---------------------------------
# With groups of n_e eligible and n - n_e non-eligible listings per set and a utility that only depends on
# eligible/cue, listings within a group are exchangeable. The probability that the chosen listing is eligible is then
#   P(x) = m e^x / (1 + m e^x),  m = n_e / (n - n_e),  x = delta * eligible + beta * visible   (delta = 0 in D1),
# a binary logit whose likelihood equals the conditional logit's up to a constant: beta-hat is the coefficient on
# `visible` of the set-level logit "chose an eligible listing ~ visible", and the implied probability gap is
#   Delta = P(delta + beta) - P(delta)      (D1: P(beta) - P(0); with m = 1, P(0) = 1/2).
sets <- d %>% group_by(set, subject, city) %>%
  summarise(chose_elig = sum(y * eligible), n_elig = sum(eligible), n = n(), visible = first(visible), .groups = "drop")
comp <- table(paste0(sets$n_elig, " eligible of ", sets$n))
say("Set composition (eligible listings of listings shown): ", paste(names(comp), comp, sep = " -> ", collapse = "; "))
modal <- names(comp)[which.max(comp)]; m_ratio <- {ne <- as.integer(sub(" .*", "", modal)); nn <- as.integer(sub(".* of ", "", modal)); ne / (nn - ne)}
Pf <- function(x) m_ratio * exp(x) / (1 + m_ratio * exp(x))
XD1 <- cbind(cue = d$cue)
dd1 <- fit_logit(XD1, list(), d$y, d$set, d$subject, d$subject, 0, "D1")
write_model("DOne", dd1, n_sets, n_subj, nrow(d))
XD2 <- cbind(eligible = d$eligible, cue = d$cue)
dd2 <- fit_logit(XD2, list(), d$y, d$set, d$subject, d$subject, c(0, 0), "D2")
write_model("DOneElig", dd2, n_sets, n_subj, nrow(d))
# Implied probability gaps (percentage points), delta-method SEs from the robust covariance.
gap <- function(f, with_delta) {
  b <- f$est[["cue"]]; dl <- if (with_delta) f$est[["eligible"]] else 0
  P1 <- Pf(dl + b); P0 <- Pf(dl)
  g <- c(if (with_delta) P1 * (1 - P1) - P0 * (1 - P0), P1 * (1 - P1))
  nm <- c(if (with_delta) "eligible", "cue")
  c(100 * (P1 - P0), 100 * sqrt(drop(t(g) %*% f$Vb[nm, nm, drop = FALSE] %*% g)))
}
g1 <- gap(dd1, FALSE); g2 <- gap(dd2, TRUE)
say("Implied probability gap, eligible listing chosen when cue visible minus hidden (pp): D1 ", sprintf("%.2f (SE %.2f)", g1[1], g1[2]),
    "; D2 ", sprintf("%.2f (SE %.2f)", g2[1], g2[2]))
# Reduced form on the same sets: linear gap, logit slope, and the paper's H1 logit with subject and city fixed effects.
if (requireNamespace("fixest", quietly = TRUE)) {
  rf_lin <- fixest::feols(chose_elig ~ visible, data = sets, cluster = ~subject)
  rf_log <- fixest::feglm(chose_elig ~ visible, data = sets, family = "logit", cluster = ~subject)
  rf_fe  <- tryCatch(fixest::feglm(chose_elig ~ visible | subject + city, data = sets, family = "logit", cluster = ~subject), error = function(e) NULL)
  cf <- function(m, v = "visible") c(coef(m)[[v]], sqrt(diag(vcov(m)))[[v]])
  r1 <- cf(rf_lin); r2 <- cf(rf_log); r3 <- if (!is.null(rf_fe)) cf(rf_fe) else c(NA, NA)
  say("=== Reduced form vs structural cue-only models (", nrow(sets), " choice sets; share eligible chosen: visible ",
      sprintf("%.3f", mean(sets$chose_elig[sets$visible == 1])), ", hidden ", sprintf("%.3f", mean(sets$chose_elig[sets$visible == 0])), ")")
  say(sprintf("  linear gap (pp)                         %7.2f  (SE %.2f, clustered by subject)", 100 * r1[1], 100 * r1[2]))
  say(sprintf("  set-level logit slope on visible        %7.3f  (SE %.3f)   <- equals D2 cue by construction", r2[1], r2[2]))
  say(sprintf("  D2 conditional logit cue                %7.3f  (SE %.3f)", dd2$est[["cue"]], dd2$se[["cue"]]))
  say(sprintf("  D1 conditional logit cue (delta = 0)    %7.3f  (SE %.3f)", dd1$est[["cue"]], dd1$se[["cue"]]))
  say(sprintf("  H1 logit, subject + city FE             %7.3f  (SE %.3f)", r3[1], r3[2]))
  say(sprintf("  implied gap from D1 / D2 (pp)           %7.2f / %.2f  (SE %.2f / %.2f)", g1[1], g2[1], g1[2], g2[2]))
  write_tex_value("StructRfGapPp", 100 * r1[1], fmt = "%.1f", file = VALUES); write_tex_value("StructRfGapPpSe", 100 * r1[2], fmt = "%.1f", file = VALUES)
  write_tex_value("StructRfLogitSlope", r2[1], fmt = "%.3f", file = VALUES); write_tex_value("StructRfLogitSlopeSe", r2[2], fmt = "%.3f", file = VALUES)
}
write_tex_value("StructDOneGapPp", g1[1], fmt = "%.1f", file = VALUES); write_tex_value("StructDOneGapPpSe", g1[2], fmt = "%.1f", file = VALUES)
write_tex_value("StructDOneEligGapPp", g2[1], fmt = "%.1f", file = VALUES); write_tex_value("StructDOneEligGapPpSe", g2[2], fmt = "%.1f", file = VALUES)

# --- Summary of the cue effect -------------------------------------------------------
say("=== Cue effect (eligible x visible) across specifications")
tabc <- do.call(rbind, lapply(names(SUMMARY), function(m) data.frame(model = m, round(as.data.frame(SUMMARY[[m]]), 3))))
say(paste(capture.output(print(tabc, row.names = FALSE)), collapse = "\n"))
say("Convergence codes: A1 ", a1$conv, ", A2 ", a2$conv, ", B1 ", b1$conv, ", B2 ", b2$conv, ", C1 ", c1$conv, ", A3 ", a3$conv, ", A4 ", a4$conv, ", C2 ", c2$conv, ", D1 ", dd1$conv, ", D2 ", dd2$conv, " (0 = converged)")
write_tex_value("StructNDraws", N_DRAWS, fmt = "%d", file = VALUES)
