# Structural demand models (papers/structural_exploration.tex), estimated on the choices.
# Reads inputs/analysis_sample.csv and the choice-set JSON; writes only coefficients,
# standard errors, log-likelihoods and sample counts to outputs/values/values_05_structural.tex.
#   A1  conditional logit: city x cluster FE + eligible + eligible x visible
#   A2  mixed logit: cluster taste alpha_{i,city,k} ~ N(mu_{city,k}, sigma^2), drawn per subject x city
#   B1  conditional logit: price + apartment + eligible + eligible x visible (no clusters)
#   B2  mixed logit: normal random coefficients on price and apartment, drawn per subject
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

# --- Data: one row per subject x weekend x listing ---------------------------
cs <- jsonlite::fromJSON(CHOICE_SETS_JSON, simplifyVector = FALSE)
props <- bind_rows(lapply(names(cs), function(city) {
  L <- c(unlist(cs[[city]]$choice_sets, recursive = FALSE), unlist(cs[[city]]$substitute_pools, recursive = FALSE))
  bind_rows(lapply(L, function(p) tibble(city = p$city_slug, property_slug = p$property_slug,
                                          price_total = as.numeric(p$price_total), type = p$type)))
})) %>% distinct(city, property_slug, .keep_all = TRUE)

d <- read_csv(ANALYSIS_SAMPLE, show_col_types = FALSE) %>%
  left_join(props, by = c("city", "property_slug")) %>%
  transmute(subject = participant_code, city, set = paste(participant_code, weekend_number_global),
            y = as.integer(listing_chosen), cluster = as.integer(cluster),
            eligible = as.integer(would_be_cued), visible = as.integer(cued_weekend),
            cue = eligible * visible, price = price_total / 100,          # price in hundreds of euros
            apartment = as.integer(type == "Appartement")) %>%
  group_by(set) %>% filter(sum(y) == 1) %>% ungroup() %>%
  arrange(subject, city, set)
if (anyNA(d$price)) stop(sum(is.na(d$price)), " listings without a price in the choice-set JSON")
d$cc <- factor(paste(d$city, d$cluster, sep = "_"))   # city x cluster

# --- Simulated-ML mixed logit, vectorised over draws -----------------------------
# Utility = X b + sum_k sigma_k * Z_k, where Z_k (listings x draws) holds the normal draw already
# multiplied by its covariate and held fixed within the unit over which the taste is constant.
# The likelihood of a unit is the average over draws of the product of its sets' logit probabilities.
mixed_logit <- function(X, Z, y, set, unit, start, sd_start = 0.5, label = "mixed") {
  set <- as.integer(factor(set, levels = unique(set)))
  unit_of_set <- as.integer(factor(unit, levels = unique(unit)))[!duplicated(set)]
  nb <- ncol(X); nz <- length(Z)
  negll <- function(par) {
    s <- exp(par[nb + seq_len(nz)])
    v <- drop(X %*% par[seq_len(nb)]) + Reduce(`+`, Map(`*`, Z, s))
    lp_set <- rowsum(v * y, set) - log(rowsum(exp(v), set))   # sets x draws
    lp_unit <- rowsum(lp_set, unit_of_set)
    m <- apply(lp_unit, 1, max)
    -sum(m + log(rowMeans(exp(lp_unit - m))))
  }
  p0 <- c(start, rep(log(sd_start), nz))
  fit <- optim(p0, negll, method = "BFGS", hessian = TRUE, control = list(maxit = 500))
  say("  [", label, "] BFGS: convergence code ", fit$convergence, " (0 = converged), function/gradient evaluations ",
      fit$counts[["function"]], "/", fit$counts[["gradient"]], ", logLik ", sprintf("%.3f", -fit$value))
  if (fit$convergence != 0) say("  [", label, "] WARNING: did not converge (code ", fit$convergence, "; 1 = maxit reached)")
  # Restart from the solution: a genuine optimum should not move.
  fit2 <- optim(fit$par, negll, method = "BFGS", hessian = TRUE, control = list(maxit = 500))
  say("  [", label, "] restart from solution: logLik change ", sprintf("%.5f", fit$value - fit2$value),
      ", max |parameter change| ", sprintf("%.5f", max(abs(fit2$par - fit$par))), ", code ", fit2$convergence)
  if (fit2$value < fit$value) fit <- fit2
  # Gradient at the optimum (central differences) and curvature of the likelihood.
  h <- 1e-4
  gr <- sapply(seq_along(fit$par), function(j) { e <- replace(numeric(length(fit$par)), j, h); (negll(fit$par + e) - negll(fit$par - e)) / (2 * h) })
  ev <- eigen(fit$hessian, symmetric = TRUE, only.values = TRUE)$values
  say("  [", label, "] max |gradient| at optimum ", sprintf("%.4f", max(abs(gr))),
      "; Hessian eigenvalues min ", sprintf("%.4f", min(ev)), ", max ", sprintf("%.1f", max(ev)),
      ", condition number ", sprintf("%.0f", max(ev) / max(min(ev), .Machine$double.eps)))
  if (min(ev) <= 0) say("  [", label, "] WARNING: Hessian not positive definite -> standard errors unreliable (generalised inverse used)")
  V <- tryCatch(solve(fit$hessian), error = function(e) MASS::ginv(fit$hessian))
  est <- fit$par; se <- sqrt(pmax(diag(V), 0))
  k <- nb + seq_len(nz)                                 # report sigma (delta method), not log sigma
  se[k] <- exp(est[k]) * se[k]; est[k] <- exp(est[k])
  names(est) <- names(se) <- c(colnames(X), paste0("sd_", names(Z)))
  list(est = est, se = se, ll = -fit$value)
}
# Normal draws: one row per unit, N_DRAWS columns, expanded to listings.
unit_draws <- function(unit) {
  u <- as.integer(factor(unit, levels = unique(unit)))
  matrix(rnorm(max(u) * N_DRAWS), max(u), N_DRAWS)[u, , drop = FALSE]
}

# --- Writing results -------------------------------------------------------------
# Names: Struct<Model><Param>[Se|Pval]; letters only.
city_tag <- c("arcachon" = "Arcachon", "la-ciotat" = "LaCiotat", "le-treport" = "LeTreport", "sete" = "Sete")
num_tag <- c("One", "Two", "Three", "Four", "Five", "Six")
param_tag <- function(p) {
  if (grepl("^sd_", p)) return(paste0("Sd", param_tag(sub("^sd_", "", p))))
  if (grepl("^cc", p)) { x <- strsplit(sub("^cc", "", p), "_")[[1]]; return(paste0("Cluster", num_tag[as.integer(x[2])], city_tag[[x[1]]])) }
  switch(p, cue = "Cue", eligible = "Eligible", price = "Price", apartment = "Apartment", cluster = "Cluster", stop("no tag for ", p))
}
write_model <- function(model, est, se, ll, n_sets, n_subj, se_type = "") {
  say("--- ", model, " (", se_type, "): logLik ", sprintf("%.1f", ll), ", ", n_sets, " choice sets, ", n_subj, " subjects")
  tab <- data.frame(est = est, se = se, z = est / se, p = ifelse(grepl("^sd_", names(est)), NA, 2 * pnorm(-abs(est / se))))
  say(paste(capture.output(print(round(tab, 3))), collapse = "\n"))
  for (p in names(est)) {
    nm <- paste0("Struct", model, param_tag(p))
    write_tex_value(nm, est[[p]], fmt = "%.3f", file = VALUES)
    write_tex_value(paste0(nm, "Se"), se[[p]], fmt = "%.3f", file = VALUES)
    if (!grepl("^sd_", p)) write_pvalue_pair(paste0(nm, "Pval"), 2 * pnorm(-abs(est[[p]] / se[[p]])), file = VALUES)
  }
  write_tex_value(paste0("Struct", model, "LogLik"), ll, fmt = "%.1f", file = VALUES)
  write_tex_value(paste0("Struct", model, "NSets"), n_sets, fmt = "%d", file = VALUES)
  write_tex_value(paste0("Struct", model, "NSubjects"), n_subj, fmt = "%d", file = VALUES)
}
n_sets <- n_distinct(d$set); n_subj <- n_distinct(d$subject)

# --- A1: conditional logit with city x cluster fixed effects ---------------------
# Cluster 1 of each city is the reference (set-level constants drop out of a conditional logit).
cc_free <- levels(d$cc)[!grepl("_1$", levels(d$cc))]
Xcc <- sapply(cc_free, function(l) as.integer(d$cc == l)); colnames(Xcc) <- paste0("cc", cc_free)
XA <- cbind(Xcc, eligible = d$eligible, cue = d$cue)
a1 <- clogit(d$y ~ XA + strata(d$set), cluster = d$subject, method = "efron")   # one choice per set: same likelihood as exact
est <- coef(a1); names(est) <- colnames(XA); se <- sqrt(diag(vcov(a1))); names(se) <- colnames(XA)
say("--- AOne clogit: ", a1$iter, " Newton iterations; robust (subject-clustered) SEs, naive SE of cue ", sprintf("%.3f", sqrt(diag(a1$naive.var))[length(est)]), " vs robust ", sprintf("%.3f", se[["cue"]]))
write_model("AOne", est, se, a1$loglik[2], n_sets, n_subj, "robust SE clustered by subject")

# --- A2: random cluster tastes, independent across a subject's cities ------------
# alpha_{i,city,k} ~ N(mu_{city,k}, sigma^2) for the three clusters, mu_{city,1} = 0, one sigma for
# all cities: one draw per subject x city x cluster, fixed over the subject's weekends in that city.
a2 <- mixed_logit(XA, list(cluster = unit_draws(paste(d$subject, d$city, d$cluster))),
                  d$y, d$set, paste(d$subject, d$city), start = coef(a1), label = "A2")
write_model("ATwo", a2$est, a2$se, a2$ll, n_sets, n_subj, "model-based SE from inverse numerical Hessian")

# --- B1: conditional logit on characteristics, no clusters ------------------------
XB <- cbind(price = d$price, apartment = d$apartment, eligible = d$eligible, cue = d$cue)
b1 <- clogit(d$y ~ XB + strata(d$set), cluster = d$subject, method = "efron")   # one choice per set: same likelihood as exact
est <- coef(b1); names(est) <- colnames(XB); se <- sqrt(diag(vcov(b1))); names(se) <- colnames(XB)
say("--- BOne clogit: ", b1$iter, " Newton iterations; naive SE of cue ", sprintf("%.3f", sqrt(diag(b1$naive.var))[length(est)]), " vs robust ", sprintf("%.3f", se[["cue"]]))
write_model("BOne", est, se, b1$loglik[2], n_sets, n_subj, "robust SE clustered by subject")

# --- B2: normal random coefficients on price and apartment, per subject -----------
b2 <- mixed_logit(XB, list(price = d$price * unit_draws(d$subject), apartment = d$apartment * unit_draws(d$subject)),
                  d$y, d$set, d$subject, start = coef(b1), label = "B2")
write_model("BTwo", b2$est, b2$se, b2$ll, n_sets, n_subj, "model-based SE from inverse numerical Hessian")

# Willingness to pay for the visible cue, euros: -100 * beta_cue / beta_price (delta-method SE).
wtp <- function(est, V) {
  g <- c(price = 100 * est[["cue"]] / est[["price"]]^2, cue = -100 / est[["price"]])
  c(-100 * est[["cue"]] / est[["price"]], sqrt(drop(t(g) %*% V[names(g), names(g)] %*% g)))
}
Vb1 <- vcov(b1); dimnames(Vb1) <- list(colnames(XB), colnames(XB))
w <- wtp(coef(b1) |> setNames(colnames(XB)), Vb1)
write_tex_value("StructBOneWtpCue", w[1], fmt = "%.1f", file = VALUES)
write_tex_value("StructBOneWtpCueSe", w[2], fmt = "%.1f", file = VALUES)
write_tex_value("StructNDraws", N_DRAWS, fmt = "%d", file = VALUES)
