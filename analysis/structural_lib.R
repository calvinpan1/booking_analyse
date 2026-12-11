# Shared by 05_structural.R and 06_welfare.R (sourced, not run by main.R).
# Needs from the caller: main.R's settings (RAW_DIR, CODE_DIR, CHOICE_SETS_JSON, ANALYSIS_SAMPLE),
# N_DRAWS, and `say` (writes to the caller's log). Builds the choice data `d` (one row per subject x weekend x
# listing, with eligible / visible / cue, weekend-specific price and standardised listing attributes) and defines
# fit_logit(): logit with optional normal random coefficients, analytic gradient, robust SEs clustered by subject.
# --- Data: one row per subject x weekend x listing ---------------------------
cs <- jsonlite::fromJSON(CHOICE_SETS_JSON, simplifyVector = FALSE)
props <- bind_rows(lapply(names(cs), function(city) {
  L <- c(unlist(cs[[city]]$choice_sets, recursive = FALSE), unlist(cs[[city]]$substitute_pools, recursive = FALSE))
  bind_rows(lapply(L, function(p) tibble(city = p$city_slug, property_slug = p$property_slug,
                                          price_json = as.numeric(p$price_total), type = p$type)))
})) %>% distinct(city, property_slug, .keep_all = TRUE)

ATTR_FILE <- file.path(RAW_DIR, "listing_attributes.csv")
if (!file.exists(ATTR_FILE)) ATTR_FILE <- file.path(CODE_DIR, "raw", "listing_attributes.csv")
attr <- read_csv(ATTR_FILE, show_col_types = FALSE) %>% mutate(checkin = as.character(as.Date(checkin)))
attr_wk <- attr %>% select(city, property_slug, checkin, price_wk = price_total, free_cancel = free_cancellation)
attr_prop <- attr %>% distinct(city, property_slug, stars, review_score, review_count, location_score, distance_to_centre_km)

raw <- read_csv(ANALYSIS_SAMPLE, show_col_types = FALSE)
if (!"is_substitute_listing" %in% names(raw)) raw$is_substitute_listing <- NA
if (!"checkin" %in% names(raw)) stop("analysis_sample.csv has no 'checkin' column")
d <- raw %>% mutate(checkin = as.character(as.Date(checkin))) %>%
  left_join(props, by = c("city", "property_slug")) %>%
  left_join(attr_wk, by = c("city", "property_slug", "checkin")) %>%
  left_join(attr_prop, by = c("city", "property_slug")) %>%
  transmute(subject = participant_code, city, property_slug, set = paste(participant_code, weekend_number_global),
            y = as.integer(listing_chosen), cluster = as.integer(cluster),
            eligible = as.integer(would_be_cued), visible = as.integer(cued_weekend),
            cue = eligible * visible,
            price_json, price_wk, free_cancel,
            apartment = as.integer(type == "Appartement"),
            is_sub = as.logical(is_substitute_listing),
            stars, review_score = ifelse(!is.na(review_count) & review_count == 0, NA, review_score),
            lreviews = log1p(review_count), location_score, distance = distance_to_centre_km) %>%
  group_by(set) %>% filter(sum(y) == 1) %>% ungroup() %>%
  arrange(subject, city, set)
if (anyNA(d$price_json)) stop(sum(is.na(d$price_json)), " listings without a price in the choice-set JSON")

# Price: weekend-specific scraped price where available, else the single price of the choice-set JSON.
# Euros per 100.
say("Price: weekend-specific scraped price found for ", sprintf("%.1f", 100 * mean(!is.na(d$price_wk))),
    "% of listing rows (rest falls back to the JSON price); correlation with JSON price ",
    sprintf("%.3f", cor(d$price_wk, d$price_json, use = "complete.obs")), "; share of listings whose price differs by weekend ",
    sprintf("%.1f", 100 * mean(abs(d$price_wk - d$price_json) > 0.5, na.rm = TRUE)), "%")
d$price <- ifelse(is.na(d$price_wk), d$price_json, d$price_wk) / 100
d$free_cancel <- ifelse(is.na(d$free_cancel), 0, d$free_cancel)   # no free-cancellation date = not free

# Attributes: z-scored over the distinct listings in the sample; missing -> 0 plus a missing flag.
uni <- distinct(d, city, property_slug, .keep_all = TRUE)
zmiss <- function(v) { z <- (d[[v]] - mean(uni[[v]], na.rm = TRUE)) / sd(uni[[v]], na.rm = TRUE); ifelse(is.na(z), 0, z) }
for (v in c("stars", "review_score", "lreviews", "location_score", "distance")) {
  say("  attribute ", v, ": non-missing for ", sum(!is.na(uni[[v]])), " of ", nrow(uni), " distinct listings")
}
d$na_stars <- as.integer(is.na(d$stars)); d$na_review <- as.integer(is.na(d$review_score))
d$na_location <- as.integer(is.na(d$location_score)); d$na_distance <- as.integer(is.na(d$distance))
for (v in c("stars", "review_score", "lreviews", "location_score", "distance")) d[[v]] <- zmiss(v)
d$cc <- factor(paste(d$city, d$cluster, sep = "_"))   # city x cluster
d$prod <- paste(d$city, d$property_slug)
n_sets <- n_distinct(d$set); n_subj <- n_distinct(d$subject)
say("Sample: ", nrow(d), " listing rows, ", n_sets, " choice sets, ", n_subj, " subjects, ", n_distinct(d$prod), " distinct listings")

# --- Logit with optional normal random coefficients (simulated ML, analytic gradient) ----------------
# Utility of listing l = X_l b + sum_k s_k * Z_k[l, ], where Z_k (listings x draws) already holds the normal
# draw times its covariate, constant within the unit over which the taste is constant. The likelihood of a unit
# is the average over draws of the product of its choice sets' logit probabilities. With no Z this is the plain
# conditional logit. Columns of X named fe_* get a tiny ridge penalty so that product effects stay finite.
fit_logit <- function(X, Z, y, set, unit, subject, start, label, lambda = 0.01, sd_start = 0.5, offset = 0, quiet = FALSE) {
  X <- as.matrix(X); n <- nrow(X); nb <- ncol(X); nz <- length(Z)
  set_i <- as.integer(factor(set, levels = unique(set)))
  unit_i <- as.integer(factor(unit, levels = unique(unit)))
  unit_of_set <- unit_i[!duplicated(set_i)]
  subj_of_unit <- as.integer(factor(subject, levels = unique(subject)))[!duplicated(unit_i)]
  R <- if (nz) ncol(Z[[1]]) else 1L
  pen <- grepl("^fe_", colnames(X))
  parts <- function(par) {
    b <- par[seq_len(nb)]; s <- exp(par[nb + seq_len(nz)])
    V <- matrix(drop(X %*% b) + offset, n, R)
    for (k in seq_len(nz)) V <- V + Z[[k]] * s[k]
    E <- exp(V); den <- rowsum(E, set_i)
    lp_unit <- rowsum(rowsum(V * y, set_i) - log(den), unit_of_set)
    m <- apply(lp_unit, 1, max); ex <- exp(lp_unit - m); sm <- rowSums(ex)
    list(ll_u = m + log(sm / R), w = ex / sm, P = E / den[set_i, , drop = FALSE], s = s)
  }
  negll <- function(par) { p <- parts(par); -sum(p$ll_u) + 0.5 * lambda * sum(par[seq_len(nb)][pen]^2) }
  scores <- function(par) {                         # unit x parameter scores of the log-likelihood
    p <- parts(par); W <- p$w[unit_i, , drop = FALSE] * (y - p$P)
    out <- rowsum(X * rowSums(W), unit_i)
    for (k in seq_len(nz)) out <- cbind(out, drop(rowsum(rowSums(W * Z[[k]]) * p$s[k], unit_i)))
    out
  }
  gr <- function(par) -colSums(scores(par)) + c(lambda * par[seq_len(nb)] * pen, rep(0, nz))

  p0 <- c(start, rep(log(sd_start), nz))
  ctl <- list(maxit = 2000, reltol = 1e-12)
  if (quiet) {                                   # estimates only (bootstrap replications)
    fit <- optim(p0, negll, gr, method = "BFGS", control = ctl)
    est <- fit$par; k <- nb + seq_len(nz); est[k] <- exp(est[k])
    names(est) <- c(colnames(X), if (nz) paste0("sd_", names(Z)))
    return(list(est = est, conv = fit$convergence))
  }
  js <- sample(length(p0), min(8, length(p0))); h <- 1e-5
  gnum <- sapply(js, function(j) { e <- replace(numeric(length(p0)), j, h); (negll(p0 + e) - negll(p0 - e)) / (2 * h) })
  say("  [", label, "] ", nb, " fixed + ", nz, " random-sd parameters; analytic vs numerical gradient at the start: max abs diff ",
      sprintf("%.2e", max(abs(gnum - gr(p0)[js]))))
  fit <- optim(p0, negll, gr, method = "BFGS", hessian = TRUE, control = ctl)
  say("  [", label, "] BFGS: convergence code ", fit$convergence, " (0 = converged), evaluations ",
      fit$counts[["function"]], "/", fit$counts[["gradient"]], ", logLik ", sprintf("%.3f", -fit$value))
  if (fit$convergence != 0) say("  [", label, "] WARNING: did not converge (code ", fit$convergence, "; 1 = maxit reached)")
  fit2 <- optim(fit$par, negll, gr, method = "BFGS", hessian = TRUE, control = ctl)   # restart: an optimum should not move
  say("  [", label, "] restart from solution: logLik change ", sprintf("%.6f", fit$value - fit2$value),
      ", max |parameter change| ", sprintf("%.5f", max(abs(fit2$par - fit$par))), ", code ", fit2$convergence)
  if (fit2$value < fit$value) fit <- fit2
  H <- fit$hessian; ev <- eigen(H, symmetric = TRUE, only.values = TRUE)$values
  say("  [", label, "] max |gradient| at optimum ", sprintf("%.2e", max(abs(gr(fit$par)))),
      "; Hessian eigenvalues min ", sprintf("%.4f", min(ev)), ", max ", sprintf("%.1f", max(ev)),
      ", condition number ", sprintf("%.0f", max(ev) / max(min(ev), .Machine$double.eps)))
  if (min(ev) <= 0) say("  [", label, "] WARNING: Hessian not positive definite -> standard errors unreliable (generalised inverse used)")
  Hinv <- tryCatch(solve(H), error = function(e) MASS::ginv(H))
  sc <- rowsum(scores(fit$par), subj_of_unit)                      # one row per subject
  Vrob <- Hinv %*% crossprod(sc) %*% Hinv
  est <- fit$par; se <- sqrt(pmax(diag(Vrob), 0)); se_model <- sqrt(pmax(diag(Hinv), 0))
  k <- nb + seq_len(nz)                                            # report sigma (delta method), not log sigma
  se[k] <- exp(est[k]) * se[k]; se_model[k] <- exp(est[k]) * se_model[k]; est[k] <- exp(est[k])
  nm <- c(colnames(X), if (nz) paste0("sd_", names(Z)))
  names(est) <- names(se) <- names(se_model) <- nm
  dimnames(Vrob) <- list(c(colnames(X), names(Z)), c(colnames(X), names(Z)))
  if ("cue" %in% nm) say("  [", label, "] SE of cue: robust (clustered by subject) ", sprintf("%.3f", se[["cue"]]),
                         " vs model-based ", sprintf("%.3f", se_model[["cue"]]))
  list(est = est, se = se, ll = -fit$value - 0.5 * lambda * sum(fit$par[seq_len(nb)][pen]^2), Vb = Vrob[seq_len(nb), seq_len(nb), drop = FALSE],
       conv = fit$convergence)
}
# Normal draws: one row per unit, N_DRAWS columns, expanded to listings.
unit_draws <- function(unit) {
  u <- as.integer(factor(unit, levels = unique(unit)))
  matrix(rnorm(max(u) * N_DRAWS), max(u), N_DRAWS)[u, , drop = FALSE]
}
drop_constant <- function(X, label) {
  keep <- apply(X, 2, function(c) length(unique(c)) > 1)
  if (any(!keep)) say("  [", label, "] dropped constant column(s): ", paste(colnames(X)[!keep], collapse = ", "))
  X[, keep, drop = FALSE]
}
